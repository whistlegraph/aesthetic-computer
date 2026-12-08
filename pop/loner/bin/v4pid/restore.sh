#!/usr/bin/env bash
# restore.sh — refill the v4pid work dir from what survived, so run.sh can
# rerender lonerclub without the sacred v4 audio.
#
# The splice's source (the 163 s `out/loner-remix-v4.mp3`) was overwritten on
# 2026-08-31 — on blueberry and in the juke Space — and the work dir it built
# (~/.cache/ac/v4pid) was lost to cache cleans. What survives lives in the
# private mirror, s3://assets-aesthetic-computer/private/pop-workspace/loner/:
#
#   out/lonerclub-v4pid-release.wav   the shipped master, 24-bit/48 k
#   rapid-ac-cache/st-{pads,pluck,bells,piano}.wav
#                                     v4pid's own stems, exact (24-bit)
#   rapid-ac-cache/sq-{vocalsFX,bass}.wav
#                                     the finished vocal and the separated
#                                     bass, squeezed by RAPID to 122/156
#
# Each lost input is filled from the closest survivor:
#
#   st-pads/pluck/bells/piano.raw  ← the mirror wavs, sample for sample
#   vocalsFX.wav                   ← sq-vocalsFX un-squeezed (rubberband R3,
#                                    156/122, formant held) + 1.4 dB over 4 kHz,
#                                    the round trip's measured treble loss
#   sep4/…/bass.wav                ← sq-bass un-squeezed the same way
#   drumbus.raw                    ← htdemucs "drums" of the shipped master: the
#                                    only surviving copy of v4's own hats and
#                                    claps. It already carries the club kick,
#                                    the eager hand and the fills, so assemble
#                                    uses it in place of those four layers
#   stem-stamp.raw                 ← htdemucs "vocals" of the shipped master,
#                                    61.70–63.20 s (the tag; its ElevenLabs
#                                    take is gone)
#
# Both master-derived stems are scaled back into the premaster's domain by the
# ratio of the master's separated vocal to the restored vocalsFX.
#
# demucs runs from an isolated venv (DEMUCS, default ~/.cache/ac/demucs-venv;
# made with `uv venv --python 3.12` + `uv pip install demucs soundfile`).
#
# Usage:  bash pop/loner/bin/v4pid/restore.sh
#         then  SPLICE=0 VOX=0 bash pop/loner/bin/v4pid/run.sh
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
LANE="$(cd "$HERE/../.." && pwd)"
REPO="$(cd "$LANE/../.." && pwd)"
export V4PID_WORK="${V4PID_WORK:-$HOME/.cache/ac/v4pid}"
S="$V4PID_WORK"; M="$S/mirror"
mkdir -p "$M" "$S/sep4/htdemucs/v4pid-trim"
MIRROR="s3://assets-aesthetic-computer/private/pop-workspace/loner"
SPACES=(--endpoint-url https://sfo3.digitaloceanspaces.com --region sfo3 --only-show-errors)
DEMUCS="${DEMUCS:-$HOME/.cache/ac/demucs-venv}"
PY="${PY:-$REPO/pop/.venv/bin/python}"
MASTER="$LANE/out/lonerclub-v4pid-release.wav"
UNSQ=$(awk 'BEGIN{printf "%.6f", 156.0/122.0}')

echo "→ pull survivors from the private mirror"
[ -f "$MASTER" ] || aws s3 cp "$MIRROR/out/lonerclub-v4pid-release.wav" "$MASTER" "${SPACES[@]}"
for f in st-pads st-pluck st-bells st-piano sq-vocalsFX sq-bass; do
  [ -f "$M/$f.wav" ] || aws s3 cp "$MIRROR/rapid-ac-cache/$f.wav" "$M/$f.wav" "${SPACES[@]}"
done

echo "→ exact stems"
for f in st-pads st-pluck st-bells st-piano; do
  ffmpeg -y -v error -i "$M/$f.wav" -f f32le -acodec pcm_f32le "$S/$f.raw"
done

echo "→ un-squeeze the vocal and the bass (×$UNSQ)"
rubberband -3 --time "$UNSQ" --formant "$M/sq-vocalsFX.wav" "$S/.vox-unsq.wav" >/dev/null 2>&1
ffmpeg -y -v error -i "$S/.vox-unsq.wav" -af "highshelf=f=4000:g=1.4" \
  -c:a pcm_s24le "$S/vocalsFX.wav"
rubberband -3 --time "$UNSQ" "$M/sq-bass.wav" "$S/sep4/htdemucs/v4pid-trim/bass.wav" >/dev/null 2>&1
rm -f "$S/.vox-unsq.wav"

echo "→ separate the shipped master (htdemucs)"
SEP="$S/master-sep/htdemucs/lonerclub-v4pid-release"
[ -f "$SEP/drums.wav" ] || "$DEMUCS/bin/demucs" -n htdemucs -d "${DEMUCS_DEVICE:-mps}" \
  -o "$S/master-sep" "$MASTER" 2>&1 | grep -v "%|" | tail -1

# The master-derived stems have already been through cut-wax.sh once; the
# rerender runs them through it a second time. Measure the chain's linear
# filters on an impulse and divide them back out (their phase turn under
# 120 Hz), then undo its latency below.
echo "→ impulse response of cut-wax's linear filters"
ffmpeg -y -v error -f lavfi -i "aevalsrc='if(eq(n,24000),1,0)':s=48000:d=1" -filter_complex "\
acrossover=split=120:order=4th[low][high];[low][high]amix=inputs=2:normalize=0,\
equalizer=f=90:t=q:w=0.9:g=1.0,equalizer=f=2800:t=q:w=1.6:g=0.8,\
highpass=f=28,lowpass=f=15000" -f f32le -ac 1 "$S/wax-ir.raw"

echo "→ drum bus + stamp, scaled into the premaster's domain"
V4PID_WORK="$S" SEP="$SEP" "$PY" - <<'EOF'
import os, subprocess, numpy as np
from scipy.signal import butter, sosfiltfilt
S=os.environ["V4PID_WORK"]; SEP=os.environ["SEP"]; sr=48000; NT=int(94.2*sr)
def wav2(p):
    r=subprocess.run(["ffmpeg","-v","error","-i",p,"-ar",str(sr),"-ac","2","-f","f32le","-"],
                     capture_output=True,check=True).stdout
    x=np.frombuffer(r,np.float32).reshape(-1,2).astype(np.float64)
    out=np.zeros((NT,2)); n=min(NT,len(x)); out[:n]=x[:n]; return out
band=butter(4,[200,4000],btype="band",fs=sr,output="sos")
def rms(x,mask): y=sosfiltfilt(band,x.mean(1)); return np.sqrt((y[mask]**2).mean())
mv=wav2(f"{SEP}/vocals.wav"); rv=wav2(f"{S}/vocalsFX.wav")*0.92*1.02   # assemble's vocal gain
t=np.arange(NT)/sr; keep=(t>1)&(t<93)&~((t>61.5)&(t<63.4))           # skip the tag
keep&=np.abs(sosfiltfilt(band,rv.mean(1)))>1e-3
k=rms(mv,keep)/rms(rv,keep)
print(f"  master/premaster vocal ratio k = {k:.3f} ({20*np.log10(k):+.2f} dB)")
# un-wax: divide by the filters' response (regularized where it nears zero,
# i.e. under the 28 Hz high-pass and over the 15 kHz ceiling)
ir=np.fromfile(f"{S}/wax-ir.raw",np.float32).astype(np.float64)[24000:]
N=1<<int(np.ceil(np.log2(NT+len(ir))))
H=np.fft.rfft(ir,N); inv=np.conj(H)/(np.abs(H)**2+1e-3)
def unwax(x): return np.stack([np.fft.irfft(np.fft.rfft(x[:,c],N)*inv,N)[:NT] for c in range(2)],1)
# …and pull them back by cut-wax's latency: 479 samples (10.0 ms), half in the
# material chain and half in the limiter's lookahead, measured 2026-12-07 with
# a noise probe at 200 Hz–8 kHz. Left in, the drum bus landed 10 ms behind the
# bass and flipped the kick against it at 30–60 Hz.
LAT=int(os.environ.get("WAX_LATENCY","479"))
def early(x): y=np.zeros_like(x); y[:NT-LAT]=x[LAT:]; return y
mv=early(unwax(mv))
drums=early(unwax(wav2(f"{SEP}/drums.wav")))/k
drums.astype(np.float32).tofile(f"{S}/drumbus.raw")
stamp=np.zeros((NT,2)); a,b=int(61.70*sr),int(63.20*sr); f=int(0.02*sr)
w=np.ones(b-a); w[:f]=np.linspace(0,1,f); w[-f:]=np.linspace(1,0,f)
stamp[a:b]=mv[a:b]*w[:,None]/k
stamp.astype(np.float32).tofile(f"{S}/stem-stamp.raw")
open(f"{S}/RESTORED","w").write(f"k={k:.6f}\n")
print("  drumbus.raw + stem-stamp.raw written; RESTORED marker set")
EOF
echo "✓ $S restored — now: SPLICE=0 VOX=0 bash pop/loner/bin/v4pid/run.sh"
