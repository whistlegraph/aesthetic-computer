#!/usr/bin/env bash
# lith/release-aesel.sh SHA — pack one Aesel release on lith and swap it in.
#
# Two callers run this same text: `ac-deploy aesel` streams it over SSH from a
# maintainer's Mac, and /api/aesel-self-release runs lith's own copy when an
# installed Aesel releases its edits (system/netlify/functions/aesel-self-release.mjs).
#
# Packed from a `git archive` of aesel/ at the commit, never from the served
# checkout, so lith's tree and every other site stay where they are.
# aesel/web's node_modules are kept per lockfile hash and reused.
# The pack also bundles AC OS's aesel and rax pieces (aesel/bin/build-tui.mjs,
# since 480ed30832), which import fedac/native/lib and a few rax/ modules, so
# those come out of the archive too; leaving them out failed every release
# from then on with esbuild's "Could not resolve".
set -euo pipefail
SHA=${1:-}; [[ "$SHA" =~ ^[0-9a-f]{40}$ ]] || { echo "usage: release-aesel.sh <40-hex commit>"; exit 2; }
R=/tmp/aesel-release-$SHA; PUB=/opt/ac/system/public; KEEP=/opt/ac-aesel-release
cd /opt/ac && { git cat-file -e "$SHA^{commit}" 2>/dev/null || timeout 25 git -c http.lowSpeedLimit=1000 -c http.lowSpeedTime=8 fetch -q origin main || { sleep 2; timeout 25 git fetch -q origin main; }; } && git cat-file -e "$SHA^{commit}"
rm -rf "$R" && mkdir -p "$R/system/public" "$KEEP"
git archive "$SHA" aesel fedac/native/pieces fedac/native/lib rax | tar -x -C "$R"
LOCK=$(git show "$SHA:aesel/web/package-lock.json" | sha256sum | cut -c1-16)
# Named node_modules inside a per-lockfile folder: esbuild finds its native
# binary by walking up to a directory called exactly that.
rm -rf "$KEEP"/node_modules-*
if [ ! -d "$KEEP/$LOCK/node_modules" ]; then
  (cd "$R/aesel/web" && npm ci --no-audit --no-fund --loglevel=error) && mkdir -p "$KEEP/$LOCK" && mv "$R/aesel/web/node_modules" "$KEEP/$LOCK/node_modules"
fi
ln -sfn "$KEEP/$LOCK/node_modules" "$R/aesel/web/node_modules"
# pack.mjs writes beside the copy it packs: $R/system/public.
# The commit's words for the status bar's build ticker: the archive has no history to ask.
T=$(git show -s --format=%ct "$SHA")
AESEL_PACK_SUBJECT="$(git show -s --format=%s "$SHA")" AESEL_PACK_AUTHOR="$(git show -s --format=%an "$SHA")" AESEL_PACK_DATE="$(git show -s --format=%cI "$SHA")" \
AESEL_PACK_TODAY="$(git rev-list --count --since=$((T-86400)) "$SHA" -- aesel/package.json)" \
AESEL_PACK_COMMIT="$SHA" node "$R/aesel/bin/pack.mjs" > "$R/pack.log" || { cat "$R/pack.log"; exit 1; }
head -1 "$R/pack.log"
for f in aesel.tar.gz aesel.json; do test -s "$R/system/public/$f" || { echo "pack made no $f"; exit 1; }; done
# A release that cannot say its own version would break every install that
# takes it, so the packed tarball is opened and asked before it is served.
mkdir -p "$R/smoke" && tar -xzf "$R/system/public/aesel.tar.gz" -C "$R/smoke"
WANT=$(node -p 'JSON.parse(require("fs").readFileSync(process.argv[1],"utf8")).version' "$R/smoke/package.json")
GOT=$(cd "$R/smoke" && HOME="$R/smoke-home" node src/terminal-cli.mjs --version 2>&1 | tail -1) || { echo "packed Aesel does not start: $GOT"; exit 1; }
[ "$GOT" = "aesel $WANT" ] || { echo "packed Aesel says '$GOT', expected 'aesel $WANT'"; exit 1; }
for f in aesel.tar.gz aesel.json; do
  cp "$R/system/public/$f" "$PUB/.$f.new" || exit 1
  mv -f "$PUB/.$f.new" "$PUB/$f" || exit 1
done
rm -rf "$R"
