#!/bin/bash
# Draws the icons into packaging/icons: the-wall.png (Linux), the-wall.ico (Windows), the-wall.icns (macOS).
# Needs scala-cli and macOS (sips, iconutil). The results are committed, so the builds don't need either.
set -e
cd "$(dirname "$0")"
scala-cli run Icon.scala -q -- icons/the-wall-1024.png icons/the-wall.ico
sips -z 512 512 icons/the-wall-1024.png --out icons/the-wall.png >/dev/null
ICONSET=$(mktemp -d)/the-wall.iconset
mkdir -p "$ICONSET"
for s in 16 32 128 256 512; do
  sips -z $s $s icons/the-wall-1024.png --out "$ICONSET/icon_${s}x${s}.png" >/dev/null
  sips -z $((s*2)) $((s*2)) icons/the-wall-1024.png --out "$ICONSET/icon_${s}x${s}@2x.png" >/dev/null
done
iconutil -c icns "$ICONSET" -o icons/the-wall.icns
rm icons/the-wall-1024.png
ls -la icons
