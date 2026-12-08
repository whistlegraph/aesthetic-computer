#!/usr/bin/env bash
# loud.sh — lonerclub v4pid brought up to the house gate (pop/MASTERING.md).
#
# The 2026-08-27 release shipped at −13.4 LUFS · −1.7 dBTP · PLR 11.7 with a
# −13.6 dB phone loss: nearly all of its energy sits under 120 Hz, and it runs
# 10–15 dB under the house references from 120 Hz to 8 kHz. This chain takes
# the SHIPPED MASTER as its input (the wax/FM sound @jeffrey approved stays the
# base) and moves it toward the references the way the audit asked: more
# upper-bass and midrange information, not more master gain.
#
#   HARM    the RAPID lane's bass-harmonics branch: sub → +14 dB → tanh →
#           250–2000 Hz, mixed back under, so the kick and bass speak on a phone
#   SUB     the <120 Hz band folded mono and driven gently through tanh — the
#           kick's peaks come down, the body under it does not move
#   TILT    low shelf down at 100 Hz, broad lifts at 500 Hz (body), 2.5 kHz
#           (presence) and a shelf over 6 kHz (air, under the 15 kHz FM ceiling)
#   DENSITY RAPID's 1.5:1 half-mix rms compressor and a tanh soft-clip
#   LEVEL   MEASURE → one static dB → 4× oversampled limiter at −2.4 dBFS.
#           The limiter should idle; if it works, fix it upstream.
#
# Usage:  bash pop/loner/bin/v4pid/loud.sh [input] [preset]
#   input   the shipped master (default out/lonerclub-v4pid-release.wav, the
#           24-bit/48 k print cut-wax.sh wrote; then the 16/44.1 FLAC DistroKid
#           got; then the 320k mp3). Blueberry's copies came from the private
#           mirror: s3://assets-aesthetic-computer/private/pop-workspace/loner/out/
#   preset  warm | house | bright (default house)
#   TARGET  LUFS (default −10.0)   OUTDIR  (default out/loud)
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
LANE="$(cd "$HERE/../.." && pwd)"
REPO="$(cd "$LANE/../.." && pwd)"

IN="${1:-}"
if [ -z "$IN" ]; then
  for IN in "$LANE"/out/lonerclub-v4pid-release.{wav,flac,mp3}; do [ -f "$IN" ] && break; done
fi
PRESET="${2:-house}"
TARGET="${TARGET:--10.0}"
CEIL="${CEIL:--2.4}"
OUTDIR="${OUTDIR:-$LANE/out/loud}"
mkdir -p "$OUTDIR"

case "$PRESET" in
  warm)   HARM=6; BODY=2; PRES=3; AIR=3 ;;
  house)  HARM=8; BODY=3; PRES=5; AIR=5 ;;
  bright) HARM=9; BODY=4; PRES=7; AIR=7 ;;
  *) echo "preset: warm | house | bright" >&2; exit 1 ;;
esac
SUBDRIVE="${SUBDRIVE:-5}"; LOWSHELF="${LOWSHELF:--4}"
HARM="${HARM_DB:-$HARM}"; BODY="${BODY_DB:-$BODY}"; PRES="${PRES_DB:-$PRES}"; AIR="${AIR_DB:-$AIR}"

graph() { # $1 = static gain dB, $2 = limiter stage (or empty)
  echo "[0:a]aresample=48000,highpass=f=28,asplit=2[x][hx];\
[hx]lowpass=f=150,lowpass=f=150,volume=14dB,asoftclip=type=tanh:threshold=0.30,\
highpass=f=250,highpass=f=250,lowpass=f=2000,volume=${HARM}dB[harm];\
[x]acrossover=split=120:order=4th[lo][hi];\
[lo]pan=stereo|c0=0.5*c0+0.5*c1|c1=0.5*c0+0.5*c1,\
volume=${SUBDRIVE}dB,asoftclip=type=tanh,volume=-${SUBDRIVE}dB[low];\
[low][hi][harm]amix=inputs=3:normalize=0,\
lowshelf=f=100:g=${LOWSHELF},\
equalizer=f=500:t=o:w=2:g=${BODY},\
equalizer=f=2500:t=o:w=2:g=${PRES},\
highshelf=f=6000:g=${AIR},\
acompressor=threshold=0.20:ratio=1.5:attack=30:release=180:knee=4:link=maximum:detection=rms:mix=0.50,\
volume=4dB,aresample=192000,asoftclip=type=tanh:threshold=0.62:output=0.92,\
volume=${1}dB,${2}aresample=48000[out]"
}

NAME="lonerclub-v4pid-loud-$PRESET"
WAV="$OUTDIR/$NAME.wav"

echo "→ $PRESET  (harm ${HARM} · body ${BODY} · presence ${PRES} · air ${AIR}) ← $(basename "$IN")"
ffmpeg -y -v error -i "$IN" -filter_complex "$(graph 0 "")" -map "[out]" \
  -c:a pcm_f32le "$OUTDIR/.pre.wav"
MI=$(ffmpeg -hide_banner -nostats -i "$OUTDIR/.pre.wav" -af ebur128=framelog=quiet -f null - 2>&1 \
  | awk '/Integrated loudness/{f=1} f&&/I:/{print $2; exit}')
GAIN=$(awk -v i="$MI" -v t="$TARGET" 'BEGIN{printf "%.2f", t-i}')
echo "  measured I=$MI → static ${GAIN} dB into the limiter"
rm -f "$OUTDIR/.pre.wav"

ffmpeg -y -v error -i "$IN" -filter_complex \
  "$(graph "$GAIN" "alimiter=limit=${CEIL}dB:attack=5:release=90:asc=1:level=disabled,")" \
  -map "[out]" -c:a pcm_s24le "$WAV"

TAGS=(-metadata title="lonerclub v4pid" -metadata artist="Whistlegraph Dot Org" -metadata album="pixsies")
ffmpeg -y -v error -i "$WAV" -c:a flac -compression_level 8 -sample_fmt s32 "${TAGS[@]}" "$OUTDIR/$NAME.flac"
ffmpeg -y -v error -i "$WAV" -c:a libmp3lame -b:a 320k "${TAGS[@]}" "$OUTDIR/$NAME.mp3"

# the matched A/B: both prints at −14 LUFS, as a normalizing service plays them
SI=$(ffmpeg -hide_banner -nostats -i "$IN" -af ebur128=framelog=quiet -f null - 2>&1 \
  | awk '/Integrated loudness/{f=1} f&&/I:/{print $2; exit}')
ffmpeg -y -v error -i "$IN" -af "volume=$(awk -v i="$SI" 'BEGIN{printf "%.2f", -14-i}')dB" \
  -c:a libmp3lame -b:a 320k "$OUTDIR/ab14-shipped.mp3"
ffmpeg -y -v error -i "$WAV" -af "volume=$(awk -v t="$TARGET" 'BEGIN{printf "%.2f", -14-t}')dB" \
  -c:a libmp3lame -b:a 320k "$OUTDIR/ab14-$PRESET.mp3"

node "$REPO/pop/bin/master-audit.mjs" "$WAV" | cut -f1,5,6,7,10,14-18
echo "✓ $OUTDIR/$NAME.{wav,flac,mp3}"
