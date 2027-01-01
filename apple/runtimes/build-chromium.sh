#!/bin/bash
# Input is an extracted CEF minimal distribution for the target architecture.
set -euo pipefail
cd "$(dirname "$0")"
cef="${AC_CEF_DIR:?}"
framework='Chromium Embedded Framework.framework'
: "${EXPANDED_CODE_SIGN_IDENTITY:?Developer signing required}"
root="${1:?}/Helpers/ACChromium.app"
dest="$root/Contents"
temp="${TARGET_TEMP_DIR:?}/Runtime/CEF"
mkdir -p "$dest/MacOS" "$dest/Resources" "$dest/Frameworks" "$temp"
version=$(sed -n 's/^#define CEF_VERSION ".*+chromium-\([0-9.]*\)"$/\1/p' "$cef/include/cef_version.h")
[[ -n "$version" ]] || { echo "error: missing Chromium version"; exit 1; }
sdk="${SDKROOT:?}"
flags=(-std=c++20 -O2 -DCEF_API_VERSION=15800 -I"$cef" -isysroot "$sdk" -mmacosx-version-min="${MACOSX_DEPLOYMENT_TARGET:-14.0}")
for arch in ${ARCHS:?}; do
  xcrun lipo -verify_arch "$arch" "$cef/Release/$framework/Chromium Embedded Framework"
  flags+=(-arch "$arch")
done
# Use CEF's own loader, API bindings and sandbox bootstrap. The helper must
# enter Chromium's sandbox before it loads the Chromium framework.
objects=()
for file in cef_scoped_library_loader_mac.mm cef_scoped_sandbox_context_mac.mm libcef_dll_dylib.cc; do
  xcrun clang++ "${flags[@]}" -DWRAPPING_CEF_SHARED -c "$cef/libcef_dll/wrapper/$file" -o "$temp/$file.o"
  objects+=("$temp/$file.o")
done
for host in ACChromium Helper; do
  extra=()
  if [[ "$host" == Helper ]]; then extra+=(-DAC_CEF_HELPER=1); fi
  xcrun clang++ "${flags[@]}" ${extra[@]+"${extra[@]}"} -fobjc-arc Chromium.mm "${objects[@]}" -framework Cocoa -o "$temp/$host"
done
cp "$temp/ACChromium" "$dest/MacOS/"
cp "$cef"/{CREDITS.html,LICENSE.txt} "$dest/Resources/"
# APFS clones avoid duplicating unchanged resources during local development.
cp -cR "$cef/Release/$framework" "$dest/Frameworks/" 2>/dev/null || ditto "$cef/Release/$framework" "$dest/Frameworks/$framework"
sign() {
  codesign --force --options runtime --sign "$EXPANDED_CODE_SIGN_IDENTITY" "$@"
}
# Preserve APFS sharing when rebuilding from an already signed distribution.
if [[ -z "${DEVELOPMENT_TEAM:-}" ]] || ! codesign --verify --deep --strict \
    -R="anchor apple generic and identifier \"org.cef.framework\" and certificate leaf[subject.OU] = \"${DEVELOPMENT_TEAM:-}\"" \
    "$dest/Frameworks/$framework" 2>/dev/null; then
  for library in "$dest/Frameworks/$framework/Libraries/"*.dylib; do sign "$library"; done
  sign "$dest/Frameworks/$framework"
fi

info() {
  local dir="$1" name="$2" suffix="$3" background="$4"
  cat > "$dir/Info.plist" <<PLIST
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
  <key>CFBundleIdentifier</key><string>computer.aesthetic.runtime.chromium$suffix</string>
  <key>CFBundleName</key><string>$name</string>
  <key>CFBundleExecutable</key><string>$name</string>
  <key>CFBundlePackageType</key><string>APPL</string>
  <key>CFBundleVersion</key><string>1</string>
  <key>CFBundleShortVersionString</key><string>$version</string>
  <key>NSHighResolutionCapable</key><true/>
  <key>LSUIElement</key><$background/>
</dict></plist>
PLIST
}
info "$dest" ACChromium "" false
for role in "" Alerts GPU Plugin Renderer; do
  name="ACChromium Helper"
  suffix=".helper"
  if [[ -n "$role" ]]; then
    name+=" ($role)"
    suffix+=".$(echo "$role" | tr 'A-Z' 'a-z')"
  fi
  app="$dest/Frameworks/$name.app"
  mkdir -p "$app/Contents/MacOS"
  info "$app/Contents" "$name" "$suffix" true
  cp "$temp/Helper" "$app/Contents/MacOS/$name"
  sign --entitlements ChromiumHelper.entitlements "$app"
done
sign "$root"
