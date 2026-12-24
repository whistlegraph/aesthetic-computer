#!/usr/bin/env bash
# 👥 Put the shadow's box on a relay box (shadow-box.mjs; 2026-12-24).
#   rax/shadow/deploy.sh kc.rax.ac            install or update, and start
#   rax/shadow/deploy.sh kc.rax.ac --remove   stop it and take it off
# The box already runs a rax satellite (rax/satellite/deploy.sh): this uses its
# node, takes the tape from the addresses that satellite takes its home's link
# from (RAX_LINK_FROM), and adds one line to its Caddy site so that
# https://<host>/rax/shadow reaches 127.0.0.1:8787. A satellite deploy writes
# that Caddy file again without the line: run this again after one.
# The shadow is one bundled file. It holds nothing a player reaches.
set -euo pipefail
HOST=${1:?usage: rax/shadow/deploy.sh <host> [--remove]}
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
KEY=${SSH_KEY:-$HOME/.ssh/session_server}
KEYARG=""; [ -f "$KEY" ] && KEYARG="-i $KEY"
SSH="ssh $KEYARG -o StrictHostKeyChecking=accept-new root@$HOST"
SITE=/etc/caddy/rax-satellite.caddy

if [ "${2:-}" = "--remove" ]; then
  $SSH bash -s <<REMOTE
set -e
systemctl disable --now rax-shadow >/dev/null 2>&1 || true
rm -f /etc/systemd/system/rax-shadow.service
rm -rf /opt/rax-shadow
if grep -q '/rax/shadow' $SITE 2>/dev/null; then
  sed -i '\#/rax/shadow#d' $SITE
  caddy validate --config /etc/caddy/Caddyfile --adapter caddyfile >/dev/null && systemctl reload caddy
fi
systemctl daemon-reload
echo "shadow removed from $HOST"
REMOTE
  exit 0
fi

ESBUILD=${ESBUILD:-$( (ls "$ROOT/system/node_modules/.bin/esbuild" "$HOME/aesthetic-computer/system/node_modules/.bin/esbuild" 2>/dev/null || true) | head -1)}
[ -x "$ESBUILD" ] || { echo "no esbuild (ESBUILD=…)"; exit 1; }
OUT=$(mktemp -d)
trap 'rm -rf "$OUT"' EXIT
"$ESBUILD" "$ROOT/rax/shadow-box.mjs" --bundle --platform=node --format=esm --target=node22 --outfile="$OUT/shadow-box.mjs" --log-level=warning \
  --banner:js="import { createRequire as __cr } from 'node:module'; const require = __cr(import.meta.url);"
REV=$(git -C "$ROOT" rev-parse --short=10 HEAD)

$SSH 'mkdir -p /opt/rax-shadow'
scp -q $KEYARG "$OUT/shadow-box.mjs" root@$HOST:/opt/rax-shadow/shadow-box.mjs
$SSH bash -s <<REMOTE
set -e
[ -x /opt/rax-satellite/bin/node ] || { echo "no satellite on this box: rax/satellite/deploy.sh first"; exit 1; }
FROM=\$(grep -o 'RAX_LINK_FROM=[^ "]*' /etc/systemd/system/rax-satellite.service | head -1 | cut -d= -f2)
[ -n "\$FROM" ] || { echo "the satellite names no home address (RAX_LINK_FROM)"; exit 1; }
cat > /etc/systemd/system/rax-shadow.service <<UNIT
[Unit]
Description=rax shadow bowl ($HOST) $REV
After=network-online.target

[Service]
Environment=SHADOW_PORT=8787
Environment=SHADOW_FROM=\$FROM
WorkingDirectory=/opt/rax-shadow
ExecStart=/opt/rax-satellite/bin/node shadow-box.mjs
Restart=always
RestartSec=3
Nice=10
MemoryMax=1G

[Install]
WantedBy=multi-user.target
UNIT
grep -q '/rax/shadow' $SITE || {
  cp $SITE $SITE.before-shadow
  sed -i 's#^\(\s*\)reverse_proxy /rax/\* #\1reverse_proxy /rax/shadow* 127.0.0.1:8787\n\1reverse_proxy /rax/* #' $SITE
}
grep -q '/rax/shadow' $SITE || { echo "could not add the route to $SITE"; exit 1; }
# (A site Caddy refuses is put back as it was: the relay's own route is in this file.)
caddy validate --config /etc/caddy/Caddyfile --adapter caddyfile >/dev/null 2>&1 || { [ -f $SITE.before-shadow ] && cp $SITE.before-shadow $SITE; echo "caddy refused the route: $SITE is as it was"; exit 1; }
systemctl daemon-reload
systemctl enable rax-shadow >/dev/null 2>&1
systemctl restart rax-shadow
systemctl reload caddy
sleep 1
systemctl is-active rax-shadow
REMOTE
sleep 1
curl -fsS -m 8 "https://$HOST/rax/shadow" && echo && echo "👥 shadow box on $HOST ($REV): name it with  node rax/bin/bowl-shadow.mjs wss://$HOST/rax/shadow/tape"
