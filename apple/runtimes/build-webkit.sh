#!/bin/bash
# An optional, relocatable WebKit build supplied by the developer. No
# replacement of system frameworks, process injection or library exceptions.
set -euo pipefail
cd "$(dirname "$0")"
src="${AC_WEBKIT_DIR:?}"
app="${1:?}/Helpers/ACWebKit.app"
dest="$app/Contents"
mkdir -p "$dest/MacOS" "$dest/Frameworks"
binary="$dest/MacOS/ACWebKit"
for framework in WebKit JavaScriptCore; do
  input="$src/$framework.framework"
  [[ -e "$input/Versions/A/$framework" ]] || { echo "error: missing $input"; exit 1; }
  codesign --verify --deep --strict "$input"
  for arch in ${ARCHS:?}; do
    xcrun lipo -verify_arch "$arch" "$input/Versions/A/$framework"
  done
done
# The input folder contains only the runtime frameworks and their dependencies.
# Relative links (including the web, network and GPU services) travel together.
ditto "$src" "$dest/Frameworks"
version=$(/usr/libexec/PlistBuddy -c 'Print :CFBundleVersion' "$src/WebKit.framework/Resources/Info.plist")
[[ "$version" =~ ^[0-9.]+$ ]] || { echo 'error: invalid WebKit build number'; exit 1; }
cp RuntimeInfo.plist "$dest/Info.plist"
edit() { /usr/libexec/PlistBuddy -c "$1" "$dest/Info.plist"; }
edit 'Delete :CFBundleURLTypes'
edit 'Delete :LSUIElement'
edit 'Set :CFBundleIdentifier computer.aesthetic.runtime.webkit'
edit 'Set :CFBundleName ACWebKit'
edit 'Set :CFBundleExecutable ACWebKit'
edit "Set :CFBundleShortVersionString $version"
slices=()
for arch in ${ARCHS:?}; do
  slice="${TARGET_TEMP_DIR:?}/Runtime/ACWebKit-$arch"
  xcrun swiftc -O -swift-version 5 -module-name ACWebKit -parse-as-library \
    -target "$arch-apple-macos${MACOSX_DEPLOYMENT_TARGET:-14.0}" -sdk "${SDKROOT:?}" \
    -Xlinker -rpath -Xlinker '@executable_path/../Frameworks' -Xlinker -headerpad_max_install_names \
    ACWebKit.swift RuntimeRequest.swift -o "$slice"
  slices+=("$slice")
done
xcrun lipo -create "${slices[@]}" -output "$binary"
for framework in WebKit JavaScriptCore; do
  name="$framework.framework/Versions/A/$framework"
  xcrun install_name_tool -change "/System/Library/Frameworks/$name" "@rpath/$name" "$binary"
  xcrun otool -L "$binary" | grep -F "@rpath/$name " >/dev/null
done
codesign --force --options runtime --sign "${EXPANDED_CODE_SIGN_IDENTITY:?}" "$app"
codesign --verify --deep --strict "$app"
