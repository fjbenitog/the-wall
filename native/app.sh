#!/bin/bash
# Packages the native build (run native/build.sh first) as target/native/Wall.app.
set -e
cd "$(dirname "$0")/.."
APP=target/native/Wall.app
rm -rf "$APP"
mkdir -p "$APP/Contents/MacOS" "$APP/Contents/Resources"

# The binary and the JDK libraries it loads from its own folder (the macOS settings are set by Main itself)
cp target/native/wall target/native/*.dylib "$APP/Contents/MacOS/"

# Icon: drawn by packaging/make-icons.sh, committed
cp packaging/icons/the-wall.icns "$APP/Contents/Resources/Wall.icns"

cat > "$APP/Contents/Info.plist" <<'PLIST'
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>CFBundleName</key><string>The Wall</string>
  <key>CFBundleDisplayName</key><string>The Wall</string>
  <key>CFBundleIdentifier</key><string>local.wall.game</string>
  <key>CFBundleVersion</key><string>0.1.0</string>
  <key>CFBundleShortVersionString</key><string>0.1.0</string>
  <key>CFBundlePackageType</key><string>APPL</string>
  <key>CFBundleExecutable</key><string>wall</string>
  <key>CFBundleIconFile</key><string>Wall</string>
  <key>LSMinimumSystemVersion</key><string>12.0</string>
  <key>NSHighResolutionCapable</key><true/>
  <key>LSApplicationCategoryType</key><string>public.app-category.arcade-games</string>
</dict>
</plist>
PLIST

# Ad-hoc signatures: each binary inside, then the bundle, so macOS on Apple Silicon accepts it (no Apple developer ID involved)
codesign --force --sign - "$APP"/Contents/MacOS/wall "$APP"/Contents/MacOS/*.dylib
codesign --force --sign - "$APP"
echo "Built $APP ($(du -sh "$APP" | cut -f1))"
