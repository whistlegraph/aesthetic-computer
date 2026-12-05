#!/usr/bin/env python3
"""aligntake.py — another person's take of the song, lined up to his.

    aligntake.py take.wav ref.wav out.wav [--span 3.8:19.5]

@jeffrey 2026-12-04: "i bet we have vocals of camille and alex doing this whistlegraph …
can we consider bringing in those actual human takes and harmonizing and aesthetivoxing
them into the choir parts". The whistlegraph.org takes (Camille, Alex, friends, him) sing
"i'm a butterfly … in my room" at their own pace, with count-ins and pen noise around it.

Subsequence DTW finds where in the take his whole pass (ref) is sung and how its timing
bends against his: features are chroma (what is sung) and MFCC (which vowel), 10 ms hop,
both z-scored. The path becomes a time map for rubberband (formants kept), so the out file
is the take's own voices on his clock, ref-length, ready for satb.py.
"""
import subprocess
import sys
import tempfile

import librosa
import numpy as np
import soundfile as sf

take_f, ref_f, out_f = sys.argv[1:4]
# --span: where the take sings it, "i'm" to the end of "room" (seconds); with it the whole
# span is matched to the whole pass (the open-ended search squeezed passes into ~5 s)
span = [float(v) for v in sys.argv[sys.argv.index("--span") + 1].split(":")] if "--span" in sys.argv else None
SR, HOP = 22050, 220
take, _ = librosa.load(take_f, sr=SR, mono=True)
ref, _ = librosa.load(ref_f, sr=SR, mono=True)

def feats(y):
    c = librosa.feature.chroma_cqt(y=y, sr=SR, hop_length=HOP)
    m = librosa.feature.mfcc(y=y, sr=SR, hop_length=HOP, n_mfcc=13)[1:]
    f = np.vstack([c, 0.5 * m])
    return (f - f.mean(axis=1, keepdims=True)) / (f.std(axis=1, keepdims=True) + 1e-9)

R, X = feats(ref), feats(take)
off = 0
if span:
    off = int(span[0] * SR / HOP)
    X = X[:, off:int(span[1] * SR / HOP)]
D, wp = librosa.sequence.dtw(X=R, Y=X, metric="cosine", subseq=not span, global_constraints=bool(span), band_rad=0.25)
wp = wp[::-1].copy()                            # (ref frame, take frame), forward
cost = D[-1, wp[-1, 1]] / len(wp)
wp[:, 1] += off
t0, t1 = wp[0, 1] * HOP / SR, wp[-1, 1] * HOP / SR
print(f"aligntake: his pass found at {t0:.2f}-{t1:.2f} s of the take, cost {cost:.3f}")

# time map: take sample → ref sample, thinned to one point per 50 ms and kept monotone
full, rate = sf.read(take_f)
if full.ndim > 1:
    full = full.mean(axis=1)
s0, s1 = int(t0 * rate), int(t1 * rate)
seg = full[s0:s1]
pts, last = [], (-1, -1)
for r, x in wp:
    a, b = int(x * HOP / SR * rate) - s0, int(r * HOP / SR * rate)
    if a > last[0] + int(0.05 * rate) and b > last[1]:
        pts.append((max(0, a), b)); last = (a, b)
ref_len = int(len(ref) / SR * rate)
with tempfile.TemporaryDirectory() as d:
    sf.write(f"{d}/in.wav", seg.astype(np.float32), rate, subtype="FLOAT")
    open(f"{d}/map", "w").write("\n".join(f"{a} {b}" for a, b in pts) + "\n")
    subprocess.run(["rubberband", "-q", "-3", "-F", "--timemap", f"{d}/map", "-D", f"{ref_len / rate:.4f}",
                    f"{d}/in.wav", out_f], check=True, capture_output=True)
print(f"aligntake: {len(pts)} anchors → {out_f}")
