#!/usr/bin/env bash
# build.sh — compile hitbaker.c. No -ffast-math and no fused multiply-add:
# the engine is held to the JS mix (node bin/hitbaker.mjs --js), and either
# one lets the compiler round differently.
set -euo pipefail
HERE="$(cd -- "$(dirname -- "$0")" && pwd)"
cc -O3 -std=c11 -Wall -Wextra -ffp-contract=off -o "$HERE/hitbaker" "$HERE/hitbaker.c" -lm
echo "→ $HERE/hitbaker"
