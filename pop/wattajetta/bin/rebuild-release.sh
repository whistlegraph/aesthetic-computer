#!/usr/bin/env bash
# rebuild-release.sh — replay the score-edit chain that made the "wada jetter QD UR"
# release master (the 2026-11-24 smooth-ending candidate, 2:10.64).
#
#   bin/rebuild-release.sh [--restore] [DEST]
#
#   --restore  first fetch the chain's inputs (release-jobs/inputs.txt: upstream scores,
#              jobs, sung takes, and the 11-20 weirdest-liner master) from the private
#              pop workspace (s3://assets-aesthetic-computer/private/pop-workspace/
#              wattajetta/out, vault silo/.env keys), ~470 MB, skipping files present.
#   DEST       where the two FLAC masters land (default out/release-rebuild).
#
# Everything else is written into out/ at the paths the original sessions used.
# The pass scripts live in bin/release-jobs/ and are copied into their out/ dirs
# before they run, because they locate files relative to themselves.
#
# Lineage (from Claude sessions 5ea71048 / 45df43f2 and Codex session 01a20aab):
#   bake (render-wattajetta-cutie.mjs) → … → weirdest/ (11-20) → weirdest-liner/takes
#     (weirdest-liner.py) → out/pocket-single/wada-jetter-weirdest-liner.wav (11-20, 2:55,
#     punch-weirdest splice of earlier masters)
#   weirdest-liner/source/local.score.txt → color-liner/takes (color-liner.py) → calm
#     (calm-nothing.py) → smooth2 (smooth.py --vox .78) → resung7 (resing.py) → last7
#     (last-minute.py) → blasts7 (blasts.py) → chart7 (chart.py) → bach7 (bach-acid.py)
#     → strong7 (soft-open.py --from-bar 21) → fixed7 (bach-fixes.py) → cute9 / low10 /
#     hybrid11 / angel12 / end13 / guns14 (inline edits, 45df43f2) → rock15 (room rock kit)
#   NOT replayed here: everything above rock15/liner.score.txt and weirdest-liner/takes,
#   and the 11-20 weirdest-liner master. Those are restored as inputs (--restore). The
#   upstream commands are listed in release-jobs/UPSTREAM.txt.
#
# Requires: node, pop/.venv (numpy, scipy, soundfile, pyloudnorm, pyworld), rubberband-r3,
# ffmpeg, afconvert, flac, lame. Heavy ffmpeg work goes through the AC performance
# guard; set AC_PERFORMANCE_ALLOW_PRESSURE=1 to pass disk/memory pressure. Menu Band
# playback protection is never bypassed: a deferral stops the run (no fleet fallback).
set -euo pipefail

LANE="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
JOBS="$LANE/bin/release-jobs"
PY="$LANE/../.venv/bin/python"
RESTORE=0
[[ "${1:-}" == "--restore" ]] && { RESTORE=1; shift; }
DEST="$(mkdir -p "${1:-$LANE/out/release-rebuild}" && cd "${1:-$LANE/out/release-rebuild}" && pwd)"
cd "$LANE"

# ffmpeg resolves through the performance guard. ac-render (the fleet fallback the pass
# scripts try on exit 75) is replaced by a stop, so a deferral ends the run here.
STOP="$(mktemp -d)"; trap 'rm -rf "$STOP"' EXIT
printf '#!/bin/sh\necho "rebuild-release: ffmpeg was deferred by the performance guard (exit 75); stopping instead of sending it to the fleet." >&2\nexit 75\n' > "$STOP/ac-render"
chmod +x "$STOP/ac-render"
export PATH="$STOP:$HOME/.local/bin:$PATH"
ffmpeg -hide_banner -loglevel error -f lavfi -i anullsrc -t 0.01 -f null - \
  || { echo "rebuild-release: the performance guard defers ffmpeg right now; stopping." >&2; exit 75; }
step() { printf '\n== %s\n' "$*"; }

# 0. Inputs from the private pop workspace backup.
if (( RESTORE )); then
  step "restore inputs"
  ROOT="$LANE/../.."
  set -a; . "$ROOT/aesthetic-computer-vault/silo/.env" 2>/dev/null || true; set +a
  export AWS_ACCESS_KEY_ID="${AWS_ACCESS_KEY_ID:-${SPACES_KEY:-${DO_SPACES_KEY:-}}}"
  export AWS_SECRET_ACCESS_KEY="${AWS_SECRET_ACCESS_KEY:-${SPACES_SECRET:-${DO_SPACES_SECRET:-}}}"
  S3=s3://assets-aesthetic-computer/private/pop-workspace/wattajetta/out
  # small text first (scores, jobs, takes' .json), then the listed binaries
  aws s3 sync "$S3/" out/ --exclude '*' --include '*.score.txt' --include '*.json' \
    --only-show-errors --endpoint-url https://sfo3.digitaloceanspaces.com --region sfo3
  while read -r key; do
    [[ -s "out/$key" ]] && continue
    mkdir -p "$(dirname "out/$key")"
    aws s3 cp "$S3/$key" "out/$key" --only-show-errors --endpoint-url https://sfo3.digitaloceanspaces.com --region sfo3
  done < "$JOBS/inputs.txt"
fi

# 1. The 112→124 BPM accel time map for the rock15 score (held-money/tempo.map, master.json).
step "accel map"
"$PY" "$JOBS/accel-map.py"

# 1b. OPEN_INTRO=1: the intro opens part by part (open keyframes in the rock15 score,
#     the strong-intro seam pinned where the release has it, open-tail.py after the mix).
#     Without it the keyframes are taken out, so the replay stays the 11-24 release.
#     CHIME=1: a low "boooop" in a room at 0:00, outside the radio (the `outside` bus).
#     AIR_RUSH=1: more air behind the whispers and a swell into the deep voice at 0:25.7.
#     KIT_OUTSIDE=1: with KIT_DB, the kit skips the ducked voice/bells bus. KIT_FIB=2: pitched around,
#     the last 2 bars on the Fibonacci numbers.
#     CARRY_AIR=-3: with OPEN_INTRO, the whispers' texture rung on across the 0:25.3 splice into the singing.
#     CONNECT_CRASH=-6: with OPEN_INTRO, a big crash (and a reversed swell into it) across the 0:25.5 splice.
#     FOUR_FLOOR=1: a ticky click on every beat in the early bars (to the 0:18 roll).
#     JAZZ_ROOM=1: with JAZZ_PIANO, every fourth doodle note in the opening plays outside the radio.
#     KIT_DROP=3: the rock kit drops out for its last bars (the power synths take them).
#     JAZZ_PIANO=1: grand piano jazz comping in the first four bars and the last bars (the AC grand).
#     SCREAM_OUT=1: the half-heard "tax" scream out: gone from the orchestra score, and the orchestra
#     join moved from 1:05.6 to 1:04.2 (ORCH_JOIN), ahead of the old audio's copy of it.
#     PEAK_LIMIT=1: the release mix's peaks caught where they are (a true-peak limiter) instead of
#     trimming the whole song to its loudest peak.
#     WHISPER_DB=-4: the whispered lines (0:17-0:25) that much deeper; WHISPER2_DB=-3 the second one further;
#     WHISPER_CHOIR=1 both darker (no chalkboard edge) with three soft voices behind.
#     LEADIN=1 [LEADIN_BARS=2] [WHAAAT=1]: bars in front (room tone, the radio tuning in); the song starts 4.29 s later.
#     PUT_GLITCH=1: the first two "put"s chopped and screwed, a deep tenor line behind 0:08 (CC0).
#     SQUARE_STAIRS=1: sharp squares on the 1:19 staircase.
#     KIT_STEM=1 [KIT_PUNCH=dB] [KIT_DUCK=dB]: the kit rendered alone and added after the orchestra
#     master, the orchestra ducking under each hit; KIT_TAIL_DB=-8 eases the kit's last 4 s down.
#     KIT_DB=4: the rock kit at 1:45 that much louder, played by kit-player.py (gundrum's drummer).
#     BELLS_SOFT=1: intro bells on stone handbells, every other one out 0:08.6-0:18.2.
#     BELLS_DB=-3: every bell in the rock15 score that much quieter.
#     VOICE_FADE=2: the first line fades in over that many seconds.
#     VOICE_DB=-5: the voice that much lower at 0:00, back to full by 0:25.4.
#     Each run starts from the restored rock15 score (kept once as liner.score.orig.txt).
R15=out/color-liner/rock15/liner.score.txt
[[ -f "${R15%.txt}.orig.txt" ]] || cp "$R15" "${R15%.txt}.orig.txt"
cp "${R15%.txt}.orig.txt" "$R15"
[[ -n "${BELLS_SOFT:-}" ]] && "$PY" "$JOBS/bells-soften.py" "$R15"
[[ -n "${CHIME:-}" && -z "${LEADIN:-}" ]] && "$PY" "$JOBS/chime.py" "$R15"   # with LEADIN the room tone starts in the lead-in
[[ -n "${AIR_RUSH:-}" ]] && "$PY" "$JOBS/air-rush.py" "$R15"
[[ -n "${PUT_GLITCH:-}" ]] && "$PY" "$JOBS/put-glitch.py" "$R15"
[[ -n "${JAZZ_PIANO:-}" ]] && "$PY" "$JOBS/jazz-piano.py" "$R15" --where intro ${JAZZ_ROOM:+--room-doodles}
[[ -n "${FOUR_FLOOR:-}" ]] && "$PY" "$JOBS/four-floor.py" "$R15"
[[ -n "${BELLS_DB:-}" ]] && "$PY" "$JOBS/bells-gain.py" "$R15" "$BELLS_DB"
[[ -n "${WHISPER_DB:-}" ]] && "$PY" "$JOBS/whisper-gain.py" "$R15" --db "$WHISPER_DB"
[[ -n "${WHISPER2_DB:-}" ]] && "$PY" "$JOBS/whisper-gain.py" "$R15" --db "$WHISPER2_DB" --cues 56   # the second whispered line, further down
[[ -n "${WHISPER_CHOIR:-}" ]] && "$PY" "$JOBS/whisper-choir.py" "$R15"   # darker, and a small choir behind
[[ -n "${VOICE_DB:-}" ]] && "$PY" "$JOBS/voice-gain.py" "$R15" --db "$VOICE_DB" --wet "${VOICE_WET:-0}" --fade-in "${VOICE_FADE:-0}"
[[ -n "${SCREAM_OUT:-}" ]] && export ORCH_JOIN="64.15 64.55"
if [[ -n "${OPEN_INTRO:-}" ]]; then
  "$PY" "$JOBS/open-intro.py" out/color-liner/rock15/liner.score.txt
  export STRONG_SEAM="1225906 3355170"
  [[ -x ../lib/c/ac-material ]] || bash ../lib/c/build-ac-material.sh
fi

# 2. Render rock15 (Strong opening + room-miked rock kit + grand piano) in C, accelerated
#    and mastered → color-liner/rock15/render-master.wav.
step "render rock15"
node c/run-cutie.mjs out/color-liner/rock15/liner.score.txt --accel 124 --out out/color-liner/rock15/render.mp3

# 3. blackest-ending: re-sing cues 83/84/89/156 as "put the black-est lip lin-er on"
#    (sing-lines, cached takes reused), cross only the adjective into the weirdest takes,
#    write the score, render it, and punch the changed span into the 11-20 master.
step "blackest-ending score + render"
B=out/weirdest-liner/blackest-ending; mkdir -p "$B"
cp "$JOBS/blackest-finish.py" "$B/finish.py"; cp "$JOBS/blackest-print-master.py" "$B/print-master.py"
"$PY" "$B/finish.py"
node c/run-cutie.mjs "$B/liner.score.txt" --accel 124 --out "$B/render.mp3"
rm -f out/pocket-single/wada-jetter-weirdest-then-blackest.wav
"$PY" "$B/print-master.py"

# 4. Keep the original outro: only the last "weirdest" (cue 89) becomes "blackest".
step "weirdest → blackest splice"
rm -f out/pocket-single/wada-jetter-weirdest-blackest-superstar.wav
"$PY" "$JOBS/blackest-splice.py"

# 5. Strong opening: rock15's first bars, joined at the shared sung take 57.
step "strong intro splice"
rm -f out/pocket-single/wada-jetter-strong-intro-weirdest-blackest.wav
"$PY" "$JOBS/strong-intro-splice.py"

# 6. subtle-intro: first two sung lines (cues 48, 49) −3.5 dB in the rock15 score, render
#    the first 12 s, splice it in, and ride 0:34–0:54 up to +2 dB under the peaks.
step "subtle intro"
SI=out/color-liner/subtle-intro; mkdir -p "$SI"
cp "$JOBS/subtle-intro-mix.py" "$SI/mix.py"
rm -f "$SI/intro-master.wav" out/pocket-single/wada-jetter-subtle-intro.wav
"$PY" "$SI/mix.py"

# 7. release-mix: whisper (cues 55/56) −3 dB; "nicest" donors for cue 84 (and 83);
#    grand piano + rock kit from rock15 laid onto the weirdest-liner score with the
#    blackest cue 89; master both pieces; splice them into subtle-intro.
step "release mix"
RM=out/color-liner/release-mix; mkdir -p "$RM"
cp "$JOBS/release-whisper.py" "$RM/whisper.py"; cp "$JOBS/release-arrange.py" "$RM/arrange.py"
cp "$JOBS/release-master.mjs" "$RM/master.mjs"; cp "$JOBS/release-finish.py" "$RM/finish.py"
"$PY" "$JOBS/release-donors.py"
"$PY" "$RM/whisper.py"
"$PY" "$RM/arrange.py"
[[ -n "${KIT_STEM:-}" ]] && "$PY" "$JOBS/kit-stem.py"
rm -f "$RM/whisper-master.wav" "$RM/orchestra-master.wav"
node "$RM/master.mjs" whisper
node "$RM/master.mjs" orchestra
rm -f out/pocket-single/wada-jetter-release-mix.wav
"$PY" "$RM/finish.py"
rm -f "$RM"/{dry,warped,orchestrated-dry,orchestrated-warp}.wav "$RM"/{whisper-mix,orchestrated}.f32
[[ -n "${OPEN_INTRO:-}" ]] && { step "open tail (0:25.5-0:35.3)"; "$PY" "$JOBS/open-tail.py"; }
[[ -n "${LEADIN:-}" ]] && { step "lead-in"; "$PY" "$JOBS/leadin.py" --bars "${LEADIN_BARS:-2}" ${WHAAAT:+--whaaat}; }

# 8. The 11-23 DistroKid master: Core Audio SRC 48k → 44.1k 24-bit, FLAC --best.
step "11-23 master FLAC"
afconvert -f WAVE -d LEI24@44100 -r 127 -s 2 out/pocket-single/wada-jetter-release-mix.wav "$DEST/pcm.wav"
flac --silent --verify --best -f -T 'TITLE=wada jetter QD UR' -T 'ALBUM=wada jetter QD UR' \
  -T 'ARTIST=Aesthetic Dot Computer' -o "$DEST/wada-jetter-qd-ur-MASTER-2026-11-23.flac" "$DEST/pcm.wav"
rm -f "$DEST/pcm.wav"

# 9. The 11-24 smooth ending: from 81.4 s, cross-fade (0.6 s) to a mid channel with the
#    voice band −3.5 dB at 1.3 kHz, −2 dB at 4.5 kHz and a short room (aecho).
step "11-24 smooth-ending master"
T=81.4
[[ -n "${LEADIN:-}" ]] && T=$(python3 -c "print(81.4 + ${LEADIN_BARS:-2} * 240 / 112)")   # the song starts that many bars later
F="[0:a]asplit[a][b];\
[b]pan=stereo|c0=0.5*c0+0.5*c1|c1=0.5*c0-0.5*c1,channelsplit[M][S];\
[M]equalizer=f=1300:t=o:w=3.5:g=-3.5,equalizer=f=4500:t=o:w=1.3:g=-2,aecho=1:1:29|47|71:0.10|0.07|0.05[Mp];\
[Mp][S]join=inputs=2:channel_layout=stereo,pan=stereo|c0=c0+c1|c1=c0-c1,volume='0.5-0.5*cos(PI*min(1,max(0,(t-$T)/0.6)))':eval=frame[p];\
[a]volume='0.5+0.5*cos(PI*min(1,max(0,(t-$T)/0.6)))':eval=frame[o];\
[o][p]amix=inputs=2:normalize=0"
ffmpeg -v error -y -i "$DEST/wada-jetter-qd-ur-MASTER-2026-11-23.flac" -filter_complex "$F" \
  -c:a flac -sample_fmt s32 -bits_per_raw_sample 24 -ar 44100 "$DEST/wada-jetter-qd-ur-MASTER.flac"
ffmpeg -v error -y -i "$DEST/wada-jetter-qd-ur-MASTER.flac" -b:a 320k "$DEST/wada-jetter-qd-ur-preview.mp3"
step "done: $DEST/wada-jetter-qd-ur-MASTER.flac"
