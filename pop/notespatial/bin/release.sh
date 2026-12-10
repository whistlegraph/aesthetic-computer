#!/usr/bin/env bash
# pop/notespatial/bin/release.sh — the release master (v1, 2026-12-07).
#   bash pop/notespatial/bin/release.sh   → out/notespatial-release-v1.{flac,mp3},
#     out/release-audit.tsv, out/release-seams.txt, and 30 s A/B excerpts at three doors
#
# @jeffrey heard the packet master and asked, 2026-12-07: "i feel it needs
# more of a room or space", "less perfect sine world in this", "and maybe
# better musical transitions". The live CultureHub score and the packet
# master (bin/render.sh, the A side) stay as they are. This layer:
#   1 · bin/release-score.mjs: four chapter doors rewritten in a copy of the score
#   2 · the renderer with --room blackbox --rt60 1.1 (the ring inside a black-box
#       studio: image sources and a diffuse tail through the KEMAR head) and
#       --speakers laptop (six small drivers, six fans). The laptops no longer
#       play the lows the anechoic print gave them, so the SUB, which exists for
#       that, comes up from .25 to .6 and its low-pass from 80 to 120 Hz.
#   3 · bin/master.sh as before, with a broad EQ ahead of it that puts back about
#       half of what six small speakers take from the long-term balance
#       (+4.5 dB at 115 Hz, −2.5 dB at 1 and 4.2 kHz, +2.5 dB above 11 kHz), and
#       the gain that lands it at the packet master's −16.7 LUFS, so an A/B
#       compares the sound and not the level.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../../.." && pwd)"
BIN="$ROOT/pop/notespatial/bin"; OUT="$ROOT/pop/notespatial/out"; mkdir -p "$OUT"
V=v1
SCORE="$OUT/notespatial-release.nsscore"
PRINT="$OUT/notespatial-release-$V-f32.wav"
MASTER="$OUT/notespatial-release-$V.flac"
A="$OUT/notespatial-MASTER.flac"
GAIN=4.3
EQ="equalizer=f=115:t=q:w=1:g=4.5,equalizer=f=1000:t=q:w=1.1:g=-2.5,equalizer=f=4200:t=q:w=1:g=-2.5,highshelf=f=11000:g=2.5"

node "$BIN/release-score.mjs" "$SCORE"
node "$ROOT/fedac/native/tools/notespatial-native-render.mjs" "$SCORE" --audio-only --float \
  --sub --sub-level .6 --sub-cutoff 120 --room blackbox --rt60 1.1 --speakers laptop --out "$PRINT"
PRE="$EQ" bash "$BIN/master.sh" "$PRINT" "$GAIN" "$MASTER"
TAGS=(-metadata title="notespatial" -metadata artist="Aesthetic Dot Computer" -metadata album="notespatial"
  -metadata album_artist="Aesthetic Dot Computer" -metadata date=2026 -metadata comment="release master $V, 2026-12-07")
ffmpeg -y -v error -i "$MASTER" -c:a copy "${TAGS[@]}" "$OUT/.release.tagged.flac" && mv "$OUT/.release.tagged.flac" "$MASTER"
# the preview's title says which side it is, so the slab wall tells A from B
ffmpeg -y -v error -i "$MASTER" -c:a libmp3lame -b:a 320k "${TAGS[@]}" -metadata title="notespatial · release $V" -id3v2_version 3 "$OUT/notespatial-release-$V.mp3"
node "$ROOT/pop/bin/master-audit.mjs" "$A" "$MASTER" "$OUT/notespatial-release-$V.mp3" | tee "$OUT/release-audit.tsv"
node "$BIN/seams.mjs" "$A" "$MASTER" | tee "$OUT/release-seams.txt"

# 30 s around the three doors that changed most, A and B: 18 s before the downbeat, 12 after
for door in "IV-V 243.1453" "V-VI 301.4882" "VI-VII 375.8215"; do
  read -r name T <<< "$door"
  at=$(python3 -c "t=$T; print(f'{int(t//60)}m{int(t%60):02d}')"); from=$(python3 -c "print($T - 18)")
  for side in A B; do
    src=$([ $side = A ] && echo "$A" || echo "$MASTER")
    ffmpeg -y -v error -ss "$from" -t 30 -i "$src" -af "afade=t=in:d=0.4,afade=t=out:st=29.4:d=0.6" -c:a libmp3lame -b:a 320k \
      -metadata title="door $name at $at · $side" -metadata artist="Aesthetic Dot Computer" "$OUT/notespatial-door-$name-$at-$side.mp3"
  done
done
ls "$OUT"/notespatial-door-*.mp3
