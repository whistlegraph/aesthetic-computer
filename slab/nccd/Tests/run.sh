#!/usr/bin/env bash
# Native, offscreen NCCd checks on macOS. All accounts, chats, requests and
# responses are synthetic. Pass a directory to keep the PNGs for inspection.
set -euo pipefail
cd "$(dirname "$0")/.."
umask 077
work=$(mktemp -d -t nccd-ask)
ident="computer.aesthetic.nccd.test-$(uuidgen)"
app="$work/Test.app/Contents"
cleanup() {
    defaults delete "$ident" >/dev/null 2>&1 || true
    security delete-generic-password -s "$ident.log" -a key >/dev/null 2>&1 || true
    rm -rf "$work"
}
trap cleanup EXIT
mkdir -p "$app/MacOS" "$app/Resources" "$work/state/signal/data"
cp Resources/Info.plist "$app/Info.plist"
plutil -replace CFBundleIdentifier -string "$ident" "$app/Info.plist"
plutil -remove CFBundleURLTypes "$app/Info.plist"
cp Resources/Aesel.png "$app/Resources/"
mkdir -p "$app/Resources/mcp"
cp mcp/{server,tools,forge}.mjs "$app/Resources/mcp/"
swiftc -swift-version 5 -suppress-warnings -j 2 -target "$(uname -m)-apple-macosx13.0" \
    -framework AppKit -framework Network -framework Security -framework CoreImage \
    -framework AVFoundation -framework ImageIO -framework SceneKit -framework WebKit \
    -framework UserNotifications Sources/*.swift Tests/main.swift -o "$app/MacOS/NCCd"
codesign --force --sign - "$work/Test.app"
cat >"$work/signal-cli" <<'PY'
#!/usr/bin/env python3
import json, sys
for line in sys.stdin:
    request = json.loads(line)
    groups = [{"name":"NCC Art Circle","id":"sample-art"},{"name":"NCC Radio Circle","id":"sample-radio"},
              {"name":"Elsewhere","id":"skip"}]
    result = groups if request["method"] == "listGroups" else []
    print(json.dumps({"jsonrpc":"2.0","id":request["id"],"result":result}), flush=True)
PY
chmod +x "$work/signal-cli"
cat >"$work/bridge.mjs" <<'JS'
import {writeFileSync} from "node:fs";
writeFileSync(process.env.NCC_CIRCLES_HOME + "/unexpected-import", "invoked");
process.exit(1);
JS
cat >"$work/config.json" <<JSON
{"signalCli":"$work/signal-cli","desktopBridge":"$work/bridge.mjs","match":["ncc "],"circles":[]}
JSON
echo '{"accounts":[{"number":"+12025550128","uuid":"sample-user"}]}' >"$work/state/signal/data/accounts.json"
export NCC_CIRCLES_HOME="$work/state" NCC_CIRCLES_CONFIG="$work/config.json"
export NCC_LOGGED_OUT=ncc NCC_SIGNAL_CONFIG="$work/state/signal"
export NCC_SNAPSHOT="$work/timed-out.png" NCC_SNAPSHOT_AFTER=45 NCC_SNAPSHOT_SIZE=810x530
export NCC_SNAPSHOT_TOP=1 NCC_GATE_TOKEN=synthetic-gate
export AESEL_CONFIG_DIR="$work/aesel"
unset NCC_DEV NCC_NO_SIGNAL_CLI NCC_ENGINE NCC_UPDATE_MANIFEST NCC_WIKI_TOKEN
if [[ $# -gt 0 ]]; then mkdir -p "$1"; export NCC_TEST_PNGS="$1"; fi
"$app/MacOS/NCCd" --install-mcp
"$app/MacOS/NCCd" --check-mcp
link="$work/aesel/nccd/.mcp.json"
cmp <("$app/MacOS/NCCd" --mcp-config) "$link"
test "$(stat -f %Lp "$link")" = 600
"$app/MacOS/NCCd" --uninstall-mcp
test ! -e "$link"
# User edits to the dedicated file must survive both unlink and relink.
"$app/MacOS/NCCd" --mcp-config | node -e 'const c = JSON.parse(require("fs").readFileSync(0)); c.mcpServers["nccd-mcp"].env = { CUSTOM: "test" }; console.log(JSON.stringify(c))' > "$link"
"$app/MacOS/NCCd" --uninstall-mcp
if "$app/MacOS/NCCd" --install-mcp 2>/dev/null; then exit 1; fi
grep -q CUSTOM "$link"
rm "$link"
"$app/MacOS/NCCd"
test -f "$work/state/passed"
test ! -f "$work/state/unexpected-import"
