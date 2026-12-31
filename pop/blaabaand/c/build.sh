#!/usr/bin/env bash
# build.sh — compile the blå bånd club engine (needs c/blaa-chart.h from bin/grid.py).
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cc -O2 -Wall -Wextra -o "$HERE/blaaclub" "$HERE/blaaclub.c" -lm
echo "✓ $HERE/blaaclub"
