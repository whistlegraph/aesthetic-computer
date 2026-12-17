#!/bin/bash
# Build the same relay locally or for deploy.sh, without contacting the host.
set -euo pipefail
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
OUT=${1:?Pass the output directory for satellite.mjs}

# Keep dynamic imports lazy. The relay has ws and obscenity, while the
# optional voice renderer uses Lith's storage and database dependencies.
exec "$ROOT/system/node_modules/.bin/esbuild" "$ROOT/rax/satellite.mjs" \
  --bundle --platform=node --format=esm --target=node22 --packages=external \
  --splitting --out-extension:.js=.mjs --chunk-names='parts/[name]-[hash]' \
  --outdir="$OUT" --log-level=warning
