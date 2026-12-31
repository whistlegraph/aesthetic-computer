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
# Use the worker's test setup even when replaying an older private commit.
install -m 644 -T rax/bin/ask-node.mjs "$dir/rax/bin/ask-node.mjs"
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
  -E HOME=/tmp -E RAX_CHROME_CHANNEL=chrome -E RAX_ASK_SOFTWARE_GL=1 -- /usr/local/bin/node)
tests=(rax/test/{bowl-walk,bowl-footing,skate-bowl,flagstones,radio-field,skateboard,oskie-panel,panel,dock,pool-panel}.test.mjs
       rax/test/{bowl-chalk,chalk-trail,monowheel,water-motion,skate-coast}.test.mjs)
# A code ask adds exactly one new test. Run it separately so skipped tests
# or printed TAP cannot inflate the fixed suite's test count.
added=$(git diff --no-renames --diff-filter=A --name-only "$1^" "$1" -- rax/test)
extra=0
if [[ -n $added ]]; then
  [[ $added =~ ^rax/test/[a-z][a-z0-9-]{1,55}\.test\.mjs$ ]]
  tests+=(rax/test/{bowl-ball,bowl-trampoline,bowl-ship,meteors,pool}.test.mjs
          rax/test/{footwork,hop-preview,jump-sounds,wings,movement-retry,spectator-controller}.test.mjs
          rax/test/{bowl-spray,spray-particles,hud-strips,rc-cars}.test.mjs)
  # A replay of either release already runs its new regression separately.
  for test in rax/test/{spray-reticle,dodge-double-jump}.test.mjs; do
    [[ $test == "$added" ]] || tests+=("$test")
  done
  # Only the trusted wrapper identifies a failed stage. Never forward output
  # from a candidate, including its test names or exception messages.
  "${isolated[@]}" --import ./rax/bin/ask-node.mjs --test --test-reporter=tap "$added" > "$stage/regression" || exit 21
  extra=$(awk '/^# pass [0-9]+$/ {print $3}' "$stage/regression")
  [[ $extra =~ ^[1-9][0-9]*$ ]] || exit 21
  # A code ask may also update existing tests whose expectations it changes.
  # Each one joins the suite, so an updated expectation has to hold.
  while IFS= read -r test; do
    [[ -z $test ]] && continue
    [[ $test =~ ^rax/test/[a-z][a-z0-9-]{1,55}\.test\.mjs$ ]] || exit 22
    [[ " ${tests[*]} " == *" $test "* ]] || tests+=("$test")
  done < <(git diff --no-renames --diff-filter=M --name-only "$1^" "$1" -- rax/test)
fi
"${isolated[@]}" --test --test-concurrency=2 --test-reporter=tap "${tests[@]}" > "$stage/results" || exit 22
passed=$(awk '/^# pass [0-9]+$/ {print $3}' "$stage/results")
[[ $passed =~ ^[1-9][0-9]*$ ]] || exit 22
"${isolated[@]}" rax/test/oskie-panel-browser.mjs > "$stage/browser" || exit 23
echo "$((passed+extra+1))"
