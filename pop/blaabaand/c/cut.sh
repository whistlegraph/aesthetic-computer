#!/usr/bin/env bash
# cut.sh — master the club render: MEASURE → one static dB → true-peak
# limiter, never a second loudnorm (the fleet law, loner/c/cut-v4.sh). −14 LUFS.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
OUT="$(dirname "$HERE")/out"
FULL="$OUT/blaa-club-full.wav"; SRC="$OUT/blaa-club-master.wav"
STATS=$(ffmpeg -hide_banner -nostats -i "$FULL" \
  -af loudnorm=I=-14:TP=-1.5:LRA=11:print_format=json -f null - 2>&1 | awk '/^\{/,/^\}/')
MI=$(echo "$STATS" | grep '"input_i"' | head -1 | sed 's/.*: *"\([^"]*\)".*/\1/')
GAIN=$(awk -v i="$MI" 'BEGIN{printf "%.2f", -13.9-i}')
echo "  measured I=$MI  →  static gain ${GAIN} dB"
ffmpeg -y -v error -i "$FULL" \
  -af "volume=${GAIN}dB,alimiter=limit=0.84:attack=5:release=100:level=disabled" \
  -c:a pcm_s24le "$SRC"
ffmpeg -y -v error -i "$SRC" -c:a libmp3lame -b:a 192k \
  -metadata title="det blå bånd (take 04) — club mix" -metadata album="pop / blaabaand" \
  "$OUT/blaa-club.mp3"
echo "✓ $OUT/blaa-club.mp3"
