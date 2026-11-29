#!/usr/bin/env bash
# build-ac-material.sh — compile the ac-material post-process tool beside this script.
set -euo pipefail
HERE="$(cd -- "$(dirname -- "$0")" && pwd)"
cc -O3 -std=c11 -Wall -Wextra -ffp-contract=off -o "$HERE/ac-material" "$HERE/ac-material.c" -lm
echo "→ $HERE/ac-material"
