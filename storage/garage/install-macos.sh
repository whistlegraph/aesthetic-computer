#!/usr/bin/env bash
# Install or update a Garage node on macOS. Runs as the node's login user
# (no sudo): Garage from Homebrew, its own APFS volume, a LaunchAgent.
#   install-macos.sh <garage.toml> <version> <root> <capacity, e.g. 200G>
set -euo pipefail
export PATH="/opt/homebrew/bin:/usr/local/bin:$PATH"

CONFIG="$1"
VERSION="$2"
ROOT="$3"
CAPACITY="$4"
LABEL=computer.aesthetic.garage
PLIST="$HOME/Library/LaunchAgents/$LABEL.plist"
CONF_DIR="$HOME/.config/garage"
LOG_DIR="$HOME/Library/Logs/garage"

# Binary: Homebrew's formula (homebrew/core), the same release as the Linux nodes.
if ! brew list --formula garage >/dev/null 2>&1; then
  brew install garage
elif [ "$(brew list --versions garage | awk '{print $2}')" != "$VERSION" ]; then
  brew upgrade garage || true
fi
BIN="$(brew --prefix)/opt/garage/bin/garage"
# Homebrew's build reports "cargo:2.6.0" where the release binary says "v2.6.0".
have="$("$BIN" --version | awk '{print $2}' | sed 's/^cargo:/v/')"
[ "$have" = "v$VERSION" ] || echo "warning: Homebrew has garage $have, nodes.json says v$VERSION" >&2

# Storage: its own APFS volume in the startup disk's container, with a quota,
# so Garage can never take more than its share of the disk.
if [ ! -d "$ROOT" ]; then
  name="$(basename "$ROOT")"
  container="$(diskutil info / | awk -F': *' '/APFS Container:/ {print $2}')"
  quota="$(echo "$CAPACITY" | tr 'GT' 'gt')"
  diskutil apfs addVolume "$container" APFS "$name" -quota "$quota"
fi
[ -d "$ROOT" ] || { echo "$ROOT did not mount" >&2; exit 1; }
touch "$ROOT/.metadata_never_index"          # keep Spotlight off the blocks
tmutil addexclusion "$ROOT" >/dev/null 2>&1 || true   # needs root; harmless without
mkdir -p "$ROOT/meta" "$ROOT/data" "$CONF_DIR" "$LOG_DIR"

install -m 0600 "$CONFIG" "$CONF_DIR/garage.toml"

cat >"$PLIST" <<PLIST
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>Label</key><string>$LABEL</string>
  <key>ProgramArguments</key>
  <array>
    <string>$BIN</string>
    <string>-c</string>
    <string>$CONF_DIR/garage.toml</string>
    <string>server</string>
  </array>
  <key>EnvironmentVariables</key>
  <dict><key>RUST_LOG</key><string>garage=info</string></dict>
  <key>RunAtLoad</key><true/>
  <key>KeepAlive</key><true/>
  <key>ThrottleInterval</key><integer>10</integer>
  <key>ProcessType</key><string>Background</string>
  <key>SoftResourceLimits</key>
  <dict><key>NumberOfFiles</key><integer>65536</integer></dict>
  <key>StandardOutPath</key><string>$LOG_DIR/garage.log</string>
  <key>StandardErrorPath</key><string>$LOG_DIR/garage.log</string>
</dict>
</plist>
PLIST

domain="gui/$(id -u)"
launchctl bootout "$domain/$LABEL" 2>/dev/null || true
launchctl bootstrap "$domain" "$PLIST"
sleep 2
launchctl print "$domain/$LABEL" | awk '/state =|pid =/ {print "launchd:", $0}' | head -2

fw=/usr/libexec/ApplicationFirewall/socketfilterfw
if [ -x "$fw" ] && "$fw" --getglobalstate | grep -q enabled; then
  echo "macOS firewall is ON: allow incoming for $BIN (sudo $fw --add $BIN --unblockapp $BIN)"
fi
"$BIN" -c "$CONF_DIR/garage.toml" node id 2>/dev/null | head -1
