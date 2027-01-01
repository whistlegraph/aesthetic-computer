#!/bin/bash
# Optional developer runtimes. Never embed the launcher in a Mac App Store build.
set -euo pipefail
cd "$(dirname "$0")"
out="${TARGET_BUILD_DIR:?}/${CONTENTS_FOLDER_PATH:?}/Helpers/ACRuntime.app"
[[ "$out" == */Contents/Helpers/ACRuntime.app ]] || exit 1
rm -rf "$out"
if [[ "${AC_MAC_STORE_FLAG:-}" == AC_STORE || "${AC_RUNTIME_LAB:-0}" != 1 ]]; then exit 0; fi
dest="$out/Contents"
mkdir -p "$dest/MacOS" "$dest/Resources"
cp RuntimeInfo.plist "$dest/Info.plist"
/usr/libexec/PlistBuddy -c "Add :ACSigningTeam string ${DEVELOPMENT_TEAM:-}" "$dest/Info.plist"
ditto Gecko "$dest/Resources/Gecko"
temp="${TARGET_TEMP_DIR:?}/Runtime"
mkdir -p "$temp"
slices=()
for arch in ${ARCHS:?}; do
  slice="$temp/ACRuntime-$arch"
  xcrun swiftc -O -swift-version 5 -module-name ACRuntime -parse-as-library \
    -target "$arch-apple-macos${MACOSX_DEPLOYMENT_TARGET:-14.0}" -sdk "${SDKROOT:?}" \
    ACRuntime.swift RuntimeRequest.swift -o "$slice"
  slices+=("$slice")
done
xcrun lipo -create "${slices[@]}" -output "$dest/MacOS/ACRuntime"
if [[ -n "${AC_CEF_DIR:-}" ]]; then
  bash build-chromium.sh "$dest"
fi
if [[ -n "${AC_WEBKIT_DIR:-}" ]]; then
  bash build-webkit.sh "$dest"
fi
codesign --force --options runtime --sign "${EXPANDED_CODE_SIGN_IDENTITY:--}" "$out"
