#!/usr/bin/env bash
# webhook.sh — Smart auto-deploy for lith
# Called by POST /lith/deploy (from GitHub push webhook)
#
# Strategy:
#   1. git pull
#   2. Check which files changed
#   3. Compare Rax's running build when its code changes. Pages alone stay live.
#   4. If backend functions or lith/ changed → npm install if needed, restart lith
#   5. If Caddyfile changed → reload caddy
#
# This means most frontend pushes deploy instantly with zero downtime.

set -euo pipefail

REMOTE_DIR="/opt/ac"
LOG_TAG="[lith-deploy]"
DEPLOY_BRANCH="${DEPLOY_BRANCH:-main}"

log() { echo "$LOG_TAG $*"; }

if ! [[ "$DEPLOY_BRANCH" =~ ^[A-Za-z0-9._/-]+$ ]]; then
  log "invalid DEPLOY_BRANCH: $DEPLOY_BRANCH"
  exit 2
fi

cd "$REMOTE_DIR"

# 🚩 A full deploy (lith/deploy.fish) has claimed lith: it resets, installs,
# restarts and verifies this push itself, and its rollback point must not move
# under it. Wait for it to finish (deploys take ~35 s; lith gives this script
# 120 s), then carry on: a push it did not include still lands, and one it
# did finds nothing to do.
deploy_live() { find /run/ac-deploy -maxdepth 1 \( -name 'claim.*' -o -name 'notice.*' \) -mmin -15 2>/dev/null | grep -q .; }
if deploy_live; then
  log "a full deploy is in progress; waiting for it"
  for _ in $(seq 1 100); do deploy_live || break; sleep 1; done
  if deploy_live; then log "the full deploy is still running; leaving this push to it"; exit 0; fi
fi

# Record HEAD before pull
OLD_HEAD=$(git rev-parse HEAD)
OLD_BRANCH=$(git branch --show-current)

# Pull latest
log "pulling branch $DEPLOY_BRANCH..."
# (Capped and retried: a busy knot answers 408 or stalls instead of failing.)
fetched=0
for try in 1 2 3; do
  if timeout 25 git -c http.lowSpeedLimit=1000 -c http.lowSpeedTime=8 fetch origin "$DEPLOY_BRANCH" --quiet; then fetched=1; break; fi
  [ $try -lt 3 ] && sleep $((try * 2))
done
[ $fetched = 1 ] || { log "could not fetch $DEPLOY_BRANCH from the knot (3 tries)"; exit 1; }

# Authenticated publishers pin a deployment to the exact SHA they just pushed.
# Re-check after fetch so a racing push can never make us deploy a different
# commit than the one the maintainer reviewed.
REMOTE_HEAD=$(git rev-parse "origin/$DEPLOY_BRANCH")
if [ -n "${EXPECTED_COMMIT:-}" ] && [ "$REMOTE_HEAD" != "$EXPECTED_COMMIT" ]; then
  log "refusing deploy: origin/$DEPLOY_BRANCH is $REMOTE_HEAD, expected $EXPECTED_COMMIT"
  exit 3
fi

# A scoped Rax release can already be on disk ahead of HEAD. A duplicate
# notification must not reset those files while the mirror catches up.
if [ "$OLD_BRANCH" = "$DEPLOY_BRANCH" ] && [ "$OLD_HEAD" = "$REMOTE_HEAD" ]; then
  log "already up to date on $OLD_BRANCH ($OLD_HEAD)"
  exit 0
fi

if git show-ref --verify --quiet "refs/heads/$DEPLOY_BRANCH"; then
  git checkout "$DEPLOY_BRANCH" --quiet
else
  git checkout -B "$DEPLOY_BRANCH" "origin/$DEPLOY_BRANCH" --quiet
fi

git reset --hard "$REMOTE_HEAD" --quiet

NEW_HEAD=$(git rev-parse HEAD)
NEW_BRANCH=$(git branch --show-current)

if [ "$OLD_HEAD" = "$NEW_HEAD" ]; then
  log "already up to date on $NEW_BRANCH ($NEW_HEAD)"
  exit 0
fi

# A stale preview from a previous Oskiewar build must not roll back
# unrelated releases (including Rax files already served from this tree).
if ! git diff --quiet "$OLD_HEAD" "$NEW_HEAD" -- xbox/ &&
   ! node xbox/live/render-social-preview.mjs --check; then
  log "oskiewar social preview is stale; restoring $OLD_HEAD"
  git reset --hard "$OLD_HEAD" --quiet
  sh xbox/tools/precompress-live.sh
  exit 1
fi

# Write commit ref for version endpoint
echo "$NEW_HEAD" > system/public/.commit-ref
git rev-list --count HEAD > system/public/.commit-count

# Max-level .br/.zst sidecars for oskiewar.com's `precompressed` file_server.
# After every checkout, because Caddy serves a sidecar that exists without
# asking whether its source moved on; only sources newer than their sidecar
# are rebuilt, so unchanged modules keep their ETags.
sh xbox/tools/precompress-live.sh

# Get list of changed files
CHANGED=$(git diff --name-only "$OLD_HEAD" "$NEW_HEAD")
log "updated $OLD_BRANCH/$OLD_HEAD -> $NEW_BRANCH/$NEW_HEAD"
log "changed files:"
echo "$CHANGED" | sed 's/^/  /'

NEED_RESTART=false
CHECK_RAX=false
NEED_CADDY_RELOAD=false
NEED_NPM_INSTALL=false
NEED_DP1_FEED_RESTART=false
PURGE_URLS=()

# Map a system/public/<host>/<rel> path to the public URL(s) it serves.
emit_urls_for() {
  local file="$1"
  case "$file" in
    rax/*.mjs)
      PURGE_URLS+=("https://aesthetic.computer/${file}")
      ;;
    system/public/aesthetic.computer/*|system/public/prompt.ac/2018/*)
      # Caddy serves the archived 2018 files on the active apex.
      local rel="${file#system/public/*/}"
      PURGE_URLS+=("https://aesthetic.computer/${rel}")
      ;;
    system/public/prompt.ac/*|system/public/*.prompt.ac/*)
      ;; # Inactive domain.
    system/public/*)
      # Other subdomains — strip the host segment and emit one URL.
      local stripped="${file#system/public/}"
      local host="${stripped%%/*}"
      local rel="${stripped#*/}"
      PURGE_URLS+=("https://${host}/${rel}")
      ;;
  esac
}

while IFS= read -r file; do
  case "$file" in
    lith/server.mjs|lith/package.json)
      NEED_RESTART=true
      ;;
    lith/Caddyfile)
      NEED_CADDY_RELOAD=true
      ;;
    lith/package-lock.json)
      NEED_NPM_INSTALL=true
      NEED_RESTART=true
      ;;
    system/netlify/functions/*)
      NEED_RESTART=true
      ;;
    system/package.json|system/pnpm-lock.yaml|system/pnpm-workspace.yaml|toolchain/pnpm-install.mjs)
      NEED_NPM_INSTALL=true
      NEED_RESTART=true
      ;;
    shared/*)
      NEED_RESTART=true
      ;;
    lith/dp1-feed-config.yaml|lith/dp1-feed.service)
      NEED_DP1_FEED_RESTART=true
      ;;
    rax/*.mjs|rax/*.js|rax/*.json|lith/rax-*.mjs)
      CHECK_RAX=true
      emit_urls_for "$file"
      ;;
    system/public/*)
      emit_urls_for "$file"
      ;;
    *)
      # Other files (docs, tests, etc.) — no action needed
      ;;
  esac
done <<< "$CHANGED"

# Papers arrive by rsync from the oven, not through git (see
# oven/SETUP-LITH-RSYNC.md), so the loop above never sees them change. The
# oven follows each rsync with a commit to papers/metadata.json or
# papers/BUILDLOG.md, and that push lands here: purge every paper file
# rewritten since the last such push. Without this a revised PDF sits in
# Cloudflare for its four-hour max-age. The marker lives in .git so no
# checkout or reset moves it; the first run only sets it.
PAPERS_DIR="$REMOTE_DIR/system/public/papers.aesthetic.computer"
PAPERS_MARK="$REMOTE_DIR/.git/papers-purged-at"
if grep -qxE 'papers/(metadata\.json|BUILDLOG\.md)' <<< "$CHANGED"; then
  if [ -f "$PAPERS_MARK" ]; then
    while IFS= read -r paper; do
      emit_urls_for "system/public/papers.aesthetic.computer/${paper#"$PAPERS_DIR"/}"
    done < <(find "$PAPERS_DIR" -type f \( -name '*.pdf' -o -name '*.html' \) -newer "$PAPERS_MARK")
    log "papers: purging files rsynced since $(date -r "$PAPERS_MARK" -u +%FT%TZ)"
  fi
  touch "$PAPERS_MARK"
fi

if $NEED_NPM_INSTALL; then
  log "installing dependencies..."
  (cd "$REMOTE_DIR/system" && node ../toolchain/pnpm-install.mjs . --prod) || exit 1
  cd "$REMOTE_DIR/lith" && npm install --omit=dev --quiet 2>&1 | tail -1
fi

if $NEED_CADDY_RELOAD; then
  # Caddy reads /etc/caddy/Caddyfile, not /opt/ac/lith/Caddyfile, so the
  # checked-out copy has to be installed before the reload — otherwise
  # `systemctl reload caddy` re-reads the same stale config and the change
  # silently no-ops. (deploy.fish does the same cp; webhook missed it.)
  # See: 2026-04-29 jeffrey-platter Caddy try_files fix that didn't apply.
  log "installing Caddyfile + reloading caddy..."
  cp "$REMOTE_DIR/lith/Caddyfile" /etc/caddy/Caddyfile
  systemctl reload caddy
fi

if $NEED_DP1_FEED_RESTART; then
  if systemctl is-active dp1-feed &>/dev/null; then
    log "updating dp1-feed config..."
    cp "$REMOTE_DIR/lith/dp1-feed-config.yaml" /opt/dp1-feed/config.yaml
    cp "$REMOTE_DIR/lith/dp1-feed.service" /etc/systemd/system/dp1-feed.service
    systemctl daemon-reload
    systemctl restart dp1-feed
  fi
fi

if $NEED_RESTART; then
  log "restarting lith (backend changes detected)..."
  systemctl restart lith
elif $CHECK_RAX && [[ "${RAX_INLINE:-0}" != 1 && -f lith/rax-process.mjs ]]; then
  # Rax reads pages from disk, but the child loads its routes only at startup.
  # A scoped release may already have restarted it ahead of this checkout.
  node --input-type=module <<'NODE'
import { readFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { raxBuild } from './lith/rax-build.mjs';
import { stateHome } from './rax/env.mjs';

const port = Number(process.env.RAX_PORT || 8786);
const card = join(stateHome(), `process-${port}.json`);
const build = raxBuild();
const deadline = Date.now() + 15000;
let signaled = false;

function restart({ pid, port: currentPort, build: currentBuild }) {
  if (currentPort !== port || !Number.isInteger(pid) || pid <= 1 || !/^[a-f0-9]{40}$/.test(currentBuild))
    throw Error('Invalid Rax process card');
  // On Lith, rule out a stale PID that has been reused by another process.
  if (process.platform === 'linux') {
    const args = readFileSync(`/proc/${pid}/cmdline`, 'utf8').split('\0');
    if (!args.includes(resolve('lith/rax-process.mjs'))) throw Error('Unexpected Rax process');
  }
  process.kill(pid, 'SIGINT');
  console.log('[lith-deploy] restarting Rax for', build.slice(0, 10));
}

for (;;) {
  if (Date.now() >= deadline) throw Error('Rax did not come up on the checked-out build in 15 seconds');
  let live;
  try { live = JSON.parse(readFileSync(card, 'utf8')); }
  catch (error) {
    // The child removes its card on shutdown and writes it after listen().
    if (error.code !== 'ENOENT' && !(error instanceof SyntaxError)) throw error;
  }
  if (live?.build === build && live.port === port) {
    const health = await fetch(`http://127.0.0.1:${port}/rax/health`, {
      signal: AbortSignal.timeout(1000),
    }).catch(() => null);
    if (health?.ok) {
      console.log('[lith-deploy] Rax ready', build.slice(0, 10));
      break;
    }
  } else if (live && !signaled) {
    try { restart(live); signaled = true; }
    catch (error) {
      // A simultaneous scoped release can stop this child after we read its card.
      if (error.code !== 'ENOENT' && error.code !== 'ESRCH') throw error;
    }
  }
  await delay(100);
}
NODE
else
  log "static-only deploy — no restart needed"
fi

if [ ${#PURGE_URLS[@]} -gt 0 ]; then
  if [ -n "${CLOUDFLARE_PURGE_TOKEN:-}" ] && [ -n "${CLOUDFLARE_ZONE_ID:-}" ]; then
    log "purging ${#PURGE_URLS[@]} Cloudflare URL(s) on zone $CLOUDFLARE_ZONE_ID..."
    # Cloudflare's purge_cache takes up to 30 URLs per request. Chunk the list.
    chunk=()
    purge_chunk() {
      local files_json
      files_json=$(printf '%s\n' "${chunk[@]}" | python3 -c 'import sys, json; print(json.dumps({"files": [l.strip() for l in sys.stdin if l.strip()]}))')
      CF_RESPONSE=$(curl -sS -X POST \
        "https://api.cloudflare.com/client/v4/zones/${CLOUDFLARE_ZONE_ID}/purge_cache" \
        -H "Authorization: Bearer ${CLOUDFLARE_PURGE_TOKEN}" \
        -H "Content-Type: application/json" \
        --data "$files_json" \
        --max-time 20 || echo '{"success":false,"errors":[{"message":"curl failed"}]}')
      if echo "$CF_RESPONSE" | grep -q '"success":true'; then
        log "  purged ${#chunk[@]} URL(s)"
      else
        log "  WARN: purge failed: $CF_RESPONSE"
      fi
    }
    for url in "${PURGE_URLS[@]}"; do
      chunk+=("$url")
      if [ ${#chunk[@]} -ge 30 ]; then
        purge_chunk
        chunk=()
      fi
    done
    if [ ${#chunk[@]} -gt 0 ]; then
      purge_chunk
    fi
  else
    log "skipping CF purge of ${#PURGE_URLS[@]} URL(s) — CLOUDFLARE_PURGE_TOKEN / CLOUDFLARE_ZONE_ID not set"
    log "  set them in aesthetic-computer-vault/lith/.env (uploaded to /opt/ac/system/.env on deploy)"
  fi
fi

log "done"
