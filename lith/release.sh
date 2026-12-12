#!/usr/bin/env bash
# lith/release.sh — the part of a lith deploy that runs on lith itself.
#
# lith/deploy.fish does what needs the maintainer's Mac (identity, the vault's
# env and products, credentials), then streams this file over one SSH call
# (`bash -s`) with its inputs exported above it. Everything here runs locally
# on lith: no round trip per step, and none of the Mac's load in the timing.
# (2026-12-03, @jeffrey: "lets do 1->7 … start with 7".)
#
# Inputs (exported by deploy.fish ahead of this text, never on a command line):
#   REMOTE_DIR TARGET_BRANCH ORIGIN_HEAD PREVIOUS_HEAD DEPLOY_NOTICE
#   PRODUCT_REMOTE_STAGE PRODUCT_RUN   ("true" when the products step was skipped)
#   ENV_STAGED      1 when the Mac put a new env at $PRODUCT_REMOTE_STAGE/lith.env.next
#   AMXD_RUN        1 when an amxd input changed; SPACES_ENV holds its credentials
#   CF_EMAIL CF_KEY CF_TOKEN   Cloudflare credentials for the purge
#   DEPLOY_STARTED DEPLOY_MARK_PREPARING SUBJECT_B64   for the deploy history
#   DB_PROBE_HOST
set -uo pipefail
GREEN=$'\033[0;32m'; RED=$'\033[0;31m'; YELLOW=$'\033[1;33m'; NC=$'\033[0m'
say() { echo -e "${GREEN}$*${NC}"; }
ms() { date +%s%3N; }
MARKS=("$DEPLOY_MARK_PREPARING")
RESTART_WHY=""; [ "${DEPLOY_RESTART:-0}" = 1 ] && RESTART_WHY="asked for (DEPLOY_RESTART=1)"
[ "$PRODUCT_RUN" != true ] && RESTART_WHY=${RESTART_WHY:-"private products changed"}
[ "${ENV_STAGED:-0}" = 1 ] && RESTART_WHY=${RESTART_WHY:-"the environment changed"}
mark() { MARKS+=("$(ms)"); }
cd "$REMOTE_DIR" || exit 1
# The knot's main, never hung on: a commit deploy.fish handed over (or the
# webhook fetched) needs
# no fetch at all; otherwise each try is capped at 25 s (a stalled transfer
# drops after 8 s under 1 kB/s), and a busy knot ("too many concurrent
# operations", HTTP 408, ~30 s slow after each push) gets three more tries.
knot_fetch() {
  git cat-file -e "$ORIGIN_HEAD^{commit}" 2>/dev/null && return 0
  local try
  for try in 1 2 3 4; do
    timeout 25 git -c http.lowSpeedLimit=1000 -c http.lowSpeedTime=8 fetch origin "$TARGET_BRANCH" --quiet && return 0
    [ $try -lt 4 ] && { echo -e "${YELLOW} ! knot fetch failed (try $try); again in $((try * 3)) s${NC}"; sleep $((try * 3)); }
  done
  return 1
}

rollback() {
  echo -e "${RED} x $1; restoring ${PREVIOUS_HEAD:0:10}.${NC}"
  cd "$REMOTE_DIR" && git reset --hard "$PREVIOUS_HEAD" --quiet && \
    $PRODUCT_RUN install "$PRODUCT_REMOTE_STAGE/previous" && \
    git rev-parse HEAD > system/public/.commit-ref && \
    git rev-list --count HEAD > system/public/.commit-count && \
    sh xbox/tools/precompress-live.sh
  exit 1
}

# Keep the pre-cutover environment and routing alongside the product snapshot.
( umask 077 && cp system/.env "$PRODUCT_REMOTE_STAGE/lith.env.before" && \
  cp /etc/caddy/Caddyfile "$PRODUCT_REMOTE_STAGE/Caddyfile.before" ) || { echo -e "${RED} x Could not preserve the pre-release environment and routing.${NC}"; exit 1; }
say "-> Rollback snapshot: $PRODUCT_REMOTE_STAGE (${PREVIOUS_HEAD:0:10})"

release_tmp=$(mktemp -d) || exit 1
zone_lookup_pid=""
cleanup_release_jobs() {
  wait
  rm -rf -- "$release_tmp"
}
trap cleanup_release_jobs EXIT
trap 'exit 129' HUP
trap 'exit 130' INT
trap 'exit 143' TERM

# Look up routing metadata while the release runs. Only the verifying stage purges.
# prompt.ac is inactive and has no release cache to purge.
cf_hosts=(aesthetic.computer danzballet.studio laklok.com)
if [ -n "${CF_EMAIL:-}" ] && [ -n "${CF_KEY:-}" ]; then cf_headers=("X-Auth-Email: $CF_EMAIL" "X-Auth-Key: $CF_KEY")
elif [ -n "${CF_TOKEN:-}" ]; then cf_headers=("Authorization: Bearer $CF_TOKEN")
else cf_headers=(); fi
if [ ${#cf_headers[@]} -gt 0 ]; then
  node --input-type=module - "$release_tmp" "${cf_hosts[@]}" <<'JS' &
import { writeFileSync } from "node:fs";
const [dir, ...hosts] = process.argv.slice(2);
const { CF_EMAIL, CF_KEY, CF_TOKEN } = process.env;
const headers = CF_EMAIL && CF_KEY
  ? { "X-Auth-Email": CF_EMAIL, "X-Auth-Key": CF_KEY }
  : { Authorization: `Bearer ${CF_TOKEN}` };
async function zones(query) {
  try {
    const url = new URL("https://api.cloudflare.com/client/v4/zones");
    url.search = new URLSearchParams(query).toString();
    const res = await fetch(url, { headers, signal: AbortSignal.timeout(5000) });
    if (res.ok) {
      const body = await res.json();
      if (body.success && Array.isArray(body.result)) return body.result;
    }
  } catch { /* Each unresolved host is reported by the purge stage. */ }
  return [];
}
const firstPage = await zones({ per_page: "50" });
await Promise.all(hosts.map(async host => {
  // A filtered lookup also finds a zone beyond the first page.
  const zone = firstPage.find(z => z.name === host) ??
    (await zones({ name: host })).find(z => z.name === host);
  if (zone && /^[a-f0-9]{32}$/i.test(zone.id)) writeFileSync(`${dir}/${host}.id`, zone.id + "\n");
}));
JS
  zone_lookup_pid=$!
fi

# ── copying ──────────────────────────────────────────────────────────────────
mark
echo 2 > "$DEPLOY_NOTICE"
say "-> Checking out ${ORIGIN_HEAD:0:10}..."
knot_fetch || rollback "Failed to obtain the release commit"
git rev-list --count "$ORIGIN_HEAD" > "$release_tmp/commit-count" &
count_pid=$!

if git show-ref --verify --quiet "refs/heads/$TARGET_BRANCH"; then git checkout "$TARGET_BRANCH" --quiet
else git checkout -B "$TARGET_BRANCH" "$ORIGIN_HEAD" --quiet; fi &&
  git reset --hard "$ORIGIN_HEAD" --quiet &&
  $PRODUCT_RUN install "$PRODUCT_REMOTE_STAGE/incoming" &&
  sh xbox/tools/precompress-live.sh
copy_status=$?
wait "$count_pid" || rollback "Failed to count the release commits"
[ "$copy_status" -eq 0 ] || rollback "Failed to install the composed release"

# Each check reads the composed tree. Join all readers before resetting it on failure.
say "-> Verifying oskiewar preview, disk worker bundle and public machine discovery..."
node xbox/live/render-social-preview.mjs --check &
preview_pid=$!
(cd system && exec node scripts/verify-disk-worker.mjs) &
worker_pid=$!
node utilities/generate-machine-manifests.mjs --check &
discovery_pid=$!
wait "$preview_pid" || echo -e "${RED} ! oskiewar social preview is stale; deploying anyway. Run npm run oskiewar:deploy to release oskiewar.${NC}"
wait "$worker_pid"; worker_status=$?
wait "$discovery_pid"; discovery_status=$?
[ "$worker_status" -eq 0 ] || rollback "Disk worker bundle is missing or stale"
[ "$discovery_status" -eq 0 ] || rollback "Machine discovery is stale or a public host is unclassified"

# A competing checkout must not receive this revision's count or success marker.
if [ "$(git rev-parse HEAD)" != "$ORIGIN_HEAD" ]; then
  echo -e "${RED} x Checkout moved during release verification.${NC}"
  exit 1
fi
cat "$release_tmp/commit-count" > system/public/.commit-count &&
  echo "$ORIGIN_HEAD" > system/public/.commit-ref || rollback "Failed to publish release markers"

# The env that passed the Mac's preflight, staged before the cutover.
if [ "${ENV_STAGED:-0}" = 1 ]; then
  say "-> Installing the new environment..."
  install -m 600 "$PRODUCT_REMOTE_STAGE/lith.env.next" system/.env && rm -f "$PRODUCT_REMOTE_STAGE/lith.env.next" || exit 1
else
  say "-> Environment unchanged — kept."
fi

# ── installing ───────────────────────────────────────────────────────────────
mark
echo 3 > "$DEPLOY_NOTICE"
say "-> Installing dependencies..."
DEP_FILES=(.npmrc package.json pnpm-workspace.yaml toolchain/pnpm-install.mjs
  lith/.npmrc lith/package.json lith/package-lock.json
  system/.npmrc system/package.json system/pnpm-lock.yaml system/pnpm-workspace.yaml
  oven/.npmrc oven/package.json oven/package-lock.json)
deps=$(for f in "${DEP_FILES[@]}"; do echo "== $f"; cat "$f" 2>/dev/null; done | sha256sum | cut -c1-64)
if [ "$deps" = "$(cat .git/ac-deps-installed 2>/dev/null)" ] && [ -d lith/node_modules ] && [ -d system/node_modules ] && [ -d oven/node_modules ]; then
  echo "dependencies unchanged (${deps:0:12}) — skipped"
else
  (cd lith && npm install --omit=dev) && (cd system && node ../toolchain/pnpm-install.mjs . --prod) && \
    (cd oven && PUPPETEER_SKIP_DOWNLOAD=1 npm install --omit=dev) && echo "$deps" > .git/ac-deps-installed || exit 1
  RESTART_WHY=${RESTART_WHY:-"dependencies changed"}
fi

if [ "${AMXD_RUN:-0}" = 1 ]; then
  say "-> Refreshing notepat.com.amxd build stream..."
  if [ -n "${SPACES_ENV:-}" ]; then
    (set -a; eval "$SPACES_ENV"; set +a; node ac-m4l/build-notepat.mjs --if-stale --sync-spaces)
  else
    echo -e "${YELLOW}   spaces creds unavailable — building without S3 sync.${NC}"
    node ac-m4l/build-notepat.mjs --if-stale
  fi
else
  say "-> notepat.com.amxd inputs unchanged since ${PREVIOUS_HEAD:0:10} — skipped"
fi

# ── restarting ───────────────────────────────────────────────────────────────
mark
echo 4 > "$DEPLOY_NOTICE"
say "-> Updating service + Caddy config..."
if cmp -s lith/lith.service /etc/systemd/system/lith.service && \
   cmp -s lith/lith-mail.service /etc/systemd/system/lith-mail.service && \
   cmp -s lith/rax-builder.service /etc/systemd/system/rax-builder.service && \
   cmp -s lith/lith-mail-renew.sh /etc/letsencrypt/renewal-hooks/deploy/lith-mail.sh && \
   cmp -s lith/Caddyfile /etc/caddy/Caddyfile && \
   [ -f /var/lib/aesthetic-computer/gym.anthonyzollo.com/index.html ]; then
  echo 'service + Caddy config unchanged — skipped'
else
  RESTART_WHY=${RESTART_WHY:-"service or Caddy config changed"}
  cp lith/lith.service /etc/systemd/system/lith.service && \
  cp lith/lith-mail.service /etc/systemd/system/lith-mail.service && \
  cp lith/rax-builder.service /etc/systemd/system/rax-builder.service && \
  (id -u rax-builder >/dev/null 2>&1 || useradd --system --shell /usr/sbin/nologin --home-dir /var/lib/rax-builder rax-builder) && \
  install -d -m 700 -o rax-builder -g rax-builder /var/lib/rax-builder && \
  (if [ -d /var/lib/dool-builder ] && [ ! -e /var/lib/rax-builder/.ac-token ]; then
     systemctl stop dool-builder 2>/dev/null
     cp -a /var/lib/dool-builder/. /var/lib/rax-builder/ && chown -R rax-builder:rax-builder /var/lib/rax-builder
   fi
   if [ -s /etc/aesthetic-computer/dool.env ] && [ ! -s /etc/aesthetic-computer/rax.env ]; then
     (umask 077 && sed 's/^DOOL_/RAX_/' /etc/aesthetic-computer/dool.env > /etc/aesthetic-computer/rax.env)
   fi
   systemctl disable -q --now dool-builder 2>/dev/null; rm -f /etc/systemd/system/dool-builder.service; true) && \
  systemctl enable -q rax-builder && \
  { id -u lith-mail >/dev/null 2>&1 || useradd --system --shell /usr/sbin/nologin --home-dir /nonexistent lith-mail; } && \
  { install -m 755 lith/lith-mail-renew.sh /etc/letsencrypt/renewal-hooks/deploy/lith-mail.sh 2>/dev/null; sh lith/lith-mail-renew.sh; } && \
  systemctl enable -q lith-mail && \
  cp lith/Caddyfile /etc/caddy/Caddyfile && \
  mkdir -p /var/lib/aesthetic-computer/gym.anthonyzollo.com && \
  { [ -f /var/lib/aesthetic-computer/gym.anthonyzollo.com/index.html ] || cp lith/gym/index.html /var/lib/aesthetic-computer/gym.anthonyzollo.com/index.html; } && \
  systemctl daemon-reload && \
  caddy reload --config /etc/caddy/Caddyfile --adapter caddyfile || exit 1
fi

# ⏩ Restart only what changed. Caddy serves system/public from disk, so a
# commit that touches nothing lith runs is live as checked out; lith's start-up
# (~5 s, every request held) is spent only when it must (lith/lith-build.mjs).
# rax runs as its own process: when its build changed, it alone is restarted
# (SIGINT: no notice, its state written down; lith starts the next at once).
if [ -z "$RESTART_WHY" ]; then
  RESTART_WHY=$(node lith/lith-build.mjs restart-reason "$PREVIOUS_HEAD" "$ORIGIN_HEAD"); rc=$?
  [ $rc -eq 3 ] && RESTART_WHY="" || { [ $rc -eq 0 ] || RESTART_WHY="its restart check failed ($rc)"; }
fi
card=/root/.local/share/rax/process-8786.json
rax_pid=$(sed -n 's/.*"pid":\([0-9]*\).*/\1/p' $card 2>/dev/null)
rax_was=$(sed -n 's/.*"build":"\([0-9a-f]*\)".*/\1/p' $card 2>/dev/null)
rax_now=$(node --input-type=module -e 'import { raxBuild } from "./lith/rax-build.mjs"; console.log(raxBuild())' 2>/dev/null)
if [ -n "$rax_pid" ] && [ -n "$rax_now" ] && [ "$rax_was" != "$rax_now" ]; then
  say "-> Restarting rax (${rax_was:0:10} -> ${rax_now:0:10})..."
  kill -INT "$rax_pid" 2>/dev/null
  for i in $(seq 1 150); do
    p=$(sed -n 's/.*"pid":\([0-9]*\).*/\1/p' $card 2>/dev/null)
    [ -n "$p" ] && [ "$p" != "$rax_pid" ] && curl -sf -m 1 -o /dev/null http://127.0.0.1:8786/rax/health && { echo "   rax $p up"; break; }
    sleep 0.1
  done
fi
# 🔁 lith's own code changed: hand over to a successor without closing the
# port (server.mjs, SIGUSR2). A changed environment or unit needs systemd to
# start lith afresh, and a lith too old to hand over is restarted as before.
handoff_lith() {
  local old new i
  old=$(systemctl show lith -p MainPID --value)
  [ -n "$old" ] && [ "$old" != 0 ] && [ "$(cat /run/lith/handoff.pid 2>/dev/null)" = "$old" ] || { echo "   (lith pid ${old:-?} cannot hand over: restarting it)"; return 1; }
  kill -USR2 "$old" || return 1
  for i in $(seq 1 600); do
    new=$(systemctl show lith -p MainPID --value)
    if [ -n "$new" ] && [ "$new" != 0 ] && [ "$new" != "$old" ] && [ "$(cat /run/lith/handoff.pid 2>/dev/null)" = "$new" ]; then
      echo "   lith handed over: pid $old -> $new (the old one finishes its work, then exits)"
      return 0
    fi
    kill -0 "$old" 2>/dev/null || { echo "   lith pid $old exited without handing over"; return 1; }
    sleep 0.1
  done
  echo "   lith did not hand over within 60 s"
  return 1
}
if [ -n "$RESTART_WHY" ]; then
  case "$RESTART_WHY" in
    "the environment changed"|"service or Caddy config changed"|"its restart check failed"*) handoff=no ;;
    *) handoff=yes ;;
  esac
  if [ $handoff = yes ]; then
    say "-> Handing lith over to a successor ($RESTART_WHY)..."
    if handoff_lith; then systemctl restart lith-mail rax-builder
    else
      say "-> Restarting lith + lith-mail ($RESTART_WHY)..."
      systemctl restart lith lith-mail rax-builder
    fi
  else
    say "-> Restarting lith + lith-mail ($RESTART_WHY)..."
    systemctl restart lith lith-mail rax-builder
  fi
else
  say "-> Nothing lith runs changed — no restart (Caddy serves the new files from disk)"
fi

say "-> Migrating Aesel transcript expiration to a soft marker..."
m=$(sha256sum system/backend/aesel-transcripts.mjs | cut -c1-64)
if [ "$m" = "$(cat .git/ac-transcripts-migrated 2>/dev/null)" ]; then
  echo '   already done for this version — skipped'
else
  (cd system && node --env-file=.env --input-type=module -e 'const {connect,closePool}=await import("./backend/database.mjs"); const {ensureTranscriptIndexes}=await import("./backend/aesel-transcripts.mjs"); try { const {db}=await connect(); await ensureTranscriptIndexes(db); } finally { await closePool(); }') \
    && echo "$m" > .git/ac-transcripts-migrated || { echo -e "${RED} x Transcript retention migration failed.${NC}"; exit 1; }
fi

# ── verifying ────────────────────────────────────────────────────────────────
mark
echo 5 > "$DEPLOY_NOTICE"
say "-> Purging Cloudflare cache..."
if [ -z "$zone_lookup_pid" ]; then
  echo -e "${YELLOW}   No Cloudflare credentials found — skipping purge (Caddy short TTL still applies).${NC}"
else
  wait "$zone_lookup_pid" || echo -e "${YELLOW}   Cloudflare zone lookup failed.${NC}"
  for host in "${cf_hosts[@]}"; do
    if [ ! -s "$release_tmp/$host.id" ]; then
      echo -e "${YELLOW}   $host: could not resolve zone id — skipping.${NC}"
      continue
    fi
    read -r zone < "$release_tmp/$host.id"
    (
      if printf '%s\n' "${cf_headers[@]}" | curl -sS --max-time 20 -X POST "https://api.cloudflare.com/client/v4/zones/$zone/purge_cache" -H @- \
        -H "content-type: application/json" --data '{"purge_everything":true}' -o "$release_tmp/$host" &&
        grep -Eq '"success"[[:space:]]*:[[:space:]]*true' "$release_tmp/$host"; then
        say "   purge $host: ok"
      else
        echo -e "${YELLOW}   purge $host: failed $(head -c 200 "$release_tmp/$host" 2>/dev/null)${NC}"
      fi
    ) &
  done
  wait
fi

say "-> Done. lith deployed."
mark
# What a full deploy last shipped (the next one's fallback rollback point), and
# this deploy's stage times for the badge (release-info.mjs deployHistory).
echo "$ORIGIN_HEAD" > .git/ac-deployed
if [ ${#MARKS[@]} -eq 6 ]; then
  install -d -m 755 /var/lib/ac-deploy
  node -e 'const [c, b64, t0, ...m] = process.argv.slice(1); const n = m.map(Number); console.log(JSON.stringify({ at: new Date().toISOString(), commit: c.slice(0, 10), subject: Buffer.from(b64, "base64").toString().slice(0, 150), stages: n.slice(1).map((x, i) => x - n[i]), total: n[n.length - 1] - Number(t0) }))' \
    "$ORIGIN_HEAD" "${SUBJECT_B64:-}" "$DEPLOY_STARTED" "${MARKS[@]}" >> /var/lib/ac-deploy/history.jsonl
  tail -n 50 /var/lib/ac-deploy/history.jsonl > /var/lib/ac-deploy/history.tmp && mv /var/lib/ac-deploy/history.tmp /var/lib/ac-deploy/history.jsonl
fi
rm -f "$DEPLOY_NOTICE" "$DEPLOY_NOTICE.subject"

# Last, and deliberately last: one live database-backed answer (see deploy.fish
# for why). A report, not a gate: the code is out.
say "-> Verifying the database is answering..."
code=000
for attempt in $(seq 1 40); do
  code=$(curl -s -o /dev/null -w '%{http_code}' --max-time 15 "https://${DB_PROBE_HOST:-aesthetic.computer}/api/oskiewar-replays?limit=1")
  [ "$code" = 200 ] && break
  sleep 0.5
done
if [ "$code" = 200 ]; then
  echo -e "${GREEN}   database: ${DB_PROBE_HOST:-aesthetic.computer} is answering queries${NC}"
else
  echo -e "${RED} x Deployed, but the database is not answering (HTTP $code).${NC}"
  echo -e "${YELLOW}   The code is live; queries are failing. Check the credentials in the vault's lith/.env, then: journalctl -u lith -n 50${NC}"
  exit 1
fi
exit 0
