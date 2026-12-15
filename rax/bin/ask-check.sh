#!/usr/bin/env bash
# Run from the trusted worker checkout. The candidate is data until it is
# mounted read-only in an unprivileged, loopback-only transient unit.
set -euo pipefail
[[ $# == 1 && $1 =~ ^[a-f0-9]{40}$ ]] || exit 2
cd "$(dirname "$0")/../.."
umask 077
stage=$(mktemp -d "$PWD/.git/ask-test-XXXXXXXX")
trap 'rm -rf -- "$stage"' EXIT
dir=$stage/game
mkdir "$dir"
git archive "$1" -- rax lith/{rax-movement-peer,rax-build,release-info,socket-routing}.mjs \
  lith/package.json shared/filter.mjs aesel/src/account-access.mjs \
  system/public/ac-radio/stream.mjs system/public/oskie system/public/aesel/pixel.woff \
  'system/public/aesthetic.computer/lib/*.mjs' ':!system/public/aesthetic.computer/lib/disk.worker.*' \
  system/public/aesthetic.computer/dep/{@akamfoad/qr,jszip.min.js,auth0-spa-js.production.js,gl-matrix} \
  system/public/aesthetic.computer/cursors/precise.svg system/public/aesthetic.computer/boot.mjs \
  system/public/papers.aesthetic.computer/foundry/fonts/ComicRelief-Regular.woff2 \
  system/public/auth0 system/public/raxdocs.css 'xbox/live/*.mjs' xbox/live/sfx/dojo-punch.wav | tar -xf - -C "$dir"
mkdir -p "$dir/node_modules"
for library in ws playwright playwright-core; do
  cp -R "$(realpath "node_modules/$library")" "$dir/node_modules/$library"
done
cp xbox/live/{oskiewar-engine.js,oskiewar-sfx.mjs} "$dir/xbox/live/"
chmod -R a+rX "$dir"

# No agent home, Git metadata, control sockets, secrets or routable network.
# Use the system manager so creation of either namespace must succeed.
isolated=(sudo -n /usr/bin/systemd-run --wait --pipe --quiet --collect
  -p DynamicUser=yes -p PrivateNetwork=yes -p ProtectHome=tmpfs -p ProtectSystem=strict
  -p PrivateTmp=yes -p NoNewPrivileges=yes -p PrivateDevices=yes -p ProtectProc=invisible
  -p MemoryMax=2560M -p TasksMax=256 -p CPUQuota=450% -p Nice=12 -p RuntimeMaxSec=300
  -p RestrictSUIDSGID=yes -p 'TemporaryFileSystem=/run:ro'
  -p 'InaccessiblePaths=-/opt/ac -/mnt -/srv -/media -/var/lib -/var/log -/etc/aesthetic-computer -/etc/ssh'
  -p "BindReadOnlyPaths=$dir:/work" -p WorkingDirectory=/work
  -E HOME=/tmp -E RAX_CHROME_CHANNEL=chrome -- /usr/local/bin/node)
tests=(rax/test/{bowl-walk,bowl-footing,skate-bowl,flagstones,radio-field,skateboard,oskie-panel,panel,dock,pool-panel}.test.mjs
       rax/test/{bowl-chalk,chalk-trail,monowheel,water-motion,skate-coast}.test.mjs)
"${isolated[@]}" --test --test-concurrency=2 --test-reporter=tap "${tests[@]}" > "$stage/results"
passed=$(awk '/^# pass [0-9]+$/ {print $3}' "$stage/results")
[[ $passed =~ ^[1-9][0-9]*$ ]]
"${isolated[@]}" rax/test/oskie-panel-browser.mjs > "$stage/browser"
echo "$((passed+1))"
