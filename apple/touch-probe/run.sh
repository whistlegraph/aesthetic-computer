#!/bin/sh
# Run the probe on a connected, unlocked iPhone: ./run.sh DEVICE-UDID [test ...]
# The phone asks once for its passcode, to allow UI automation.
set -e
cd "$(dirname "$0")"
id=$1; shift
out=${PROBE_OUT:-build}; mkdir -p "$out"
[ -d TouchProbe.xcodeproj ] || xcodegen generate >/dev/null
xcodebuild build-for-testing -project TouchProbe.xcodeproj -scheme TouchProbe -destination generic/platform=iOS \
  -derivedDataPath "$out/dd" -allowProvisioningUpdates > "$out/build.log" 2>&1 || { grep error: "$out/build.log"; exit 1; }
only=; for t in "$@"; do only="$only -only-testing:TouchProbeUITests/TouchProbeUITests/$t"; done
rm -rf "$out/run.xcresult"
xcodebuild test-without-building -xctestrun "$out"/dd/Build/Products/*.xctestrun -destination "platform=iOS,id=$id" \
  -collect-test-diagnostics never -resultBundlePath "$out/run.xcresult" $only > "$out/run.log" 2>&1 || true
grep -E 'PROBE|Underlying|passed|failed \(' "$out/run.log"
