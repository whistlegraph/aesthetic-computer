#!/usr/bin/env python3
"""syllablevox.py — a spoken line, syllable by syllable, voxed and placed on the beat.

    syllablevox.py in.wav out.wav [--bpm 124] [--grid 0.5] [--seed 1] [--root 60]
                                  [--jumps 0,2,4,-3,5,7,-5] [--keep 0.4]

@jeffrey 2026-12-04, on Pruttivox in imab: "vox up prutti's voice a bit, pitch it around,
so it's not just straight up eleven labs output, but we adjust / place each syllable a
bit, and grok the utterances". So:

  GROK    the line's loudness, smoothed, falls between syllables; each dip is a
          boundary (no syllable shorter than 70 ms). Silence between words stays a gap.
  PLACE   each syllable starts on the next grid step (in beats) after where the last one
          ended, so his rhythm becomes the song's; a syllable longer than its slot is
          squeezed (never under 0.6×), a short one keeps its own length.
  VOX     each syllable's middle pitch snaps to the major-pentatonic note nearest it, then
          jumps by an interval from --jumps (seeded, a different one each syllable); its
          own speech wiggle is kept at --keep of its size. Formants are left alone (WORLD
          resynthesis), so it is still his voice, sung-spoken.
"""
import argparse

import numpy as np
import pyworld
import soundfile as sf
from scipy.signal import resample_poly

p = argparse.ArgumentParser()
p.add_argument("inp"); p.add_argument("out")
p.add_argument("--bpm", type=float, default=124)
p.add_argument("--grid", type=float, default=0.5)
p.add_argument("--seed", type=int, default=1)
p.add_argument("--root", type=int, default=60)
p.add_argument("--jumps", default="0,2,4,-3,5,7,-5,0")
p.add_argument("--keep", type=float, default=0.4)
p.add_argument("--swing", type=float, default=0)   # the off grid steps wait this much of a step (the song's swing)
p.add_argument("--shift", type=float, default=0)   # semitones on top of everything (an octave down: -12)
a = p.parse_args()

y, rate = sf.read(a.inp)
if y.ndim > 1:
    y = y.mean(axis=1)
sr = 24000
x = resample_poly(y, sr, rate).astype(np.float64)
fp = 5.0
f0, t = pyworld.harvest(x, sr, f0_floor=70, f0_ceil=700, frame_period=fp)
f0 = pyworld.stonemask(x, f0, t, sr)
sp = pyworld.cheaptrick(x, f0, t, sr)
ap = pyworld.d4c(x, f0, t, sr)
N = len(f0)

# GROK: frame loudness, smoothed over 40 ms
hop = int(sr * fp / 1000)
xp = np.pad(x, (0, (N + 1) * hop))
rms = np.array([np.sqrt(np.mean(xp[i * hop:(i + 1) * hop] ** 2) + 1e-12) for i in range(N)])
db = 20 * np.log10(rms + 1e-9)
k = 8
sm = np.convolve(np.pad(db, k, mode="edge"), np.ones(2 * k + 1) / (2 * k + 1), "valid")
floor = np.max(sm) - 38
on = sm > floor
segs, i = [], 0
while i < N:
    if not on[i]:
        i += 1; continue
    j = i
    while j < N and on[j]:
        j += 1
    # split this sounding run at dips of 4 dB under the peaks either side
    run = list(range(i, j)); start = i
    for m in range(i + 14, j - 14):
        w = sm[m - 14:m + 15]
        if sm[m] == w.min() and min(sm[m - 14:m].max(), sm[m + 1:m + 15].max()) - sm[m] > 4 and m - start >= 14:
            segs.append((start, m)); start = m
    if j - start >= 6:
        segs.append((start, j))
    i = j

# PLACE + VOX
beat = 60 / a.bpm
step = a.grid * beat / (fp / 1000)                 # grid step in frames
rng = np.random.default_rng(a.seed)
jumps = [int(v) for v in a.jumps.split(",")]
PENTA = [0, 2, 4, 7, 9]
def snap(m):
    best = None
    for o in range(-3, 4):
        for pc in PENTA:
            c = a.root + 12 * o + pc
            if best is None or abs(c - m) < abs(best - m):
                best = c
    return best

out_f0, out_sp, out_ap = [], [], []
placed = []   # [start s, length s, midi] per sung syllable, written beside the output
cursor = 0.0
prev_end_src = segs[0][0] if segs else 0
silence_sp = sp[np.argmin(db)]
for n, (s0, s1) in enumerate(segs):
    gap_src = s0 - prev_end_src                     # the silence he left before it
    want = cursor + max(0, gap_src)
    slot0 = np.ceil(want / step - 1e-6) * step
    if a.swing and int(round(slot0 / step)) % 2 == 1:
        slot0 += a.swing * step
    while len(out_f0) < int(round(slot0)):
        out_f0.append(0.0); out_sp.append(silence_sp); out_ap.append(np.ones(sp.shape[1]))
    nxt = segs[n + 1][0] if n + 1 < len(segs) else None
    length = s1 - s0
    target = length
    if nxt is not None:
        room = (np.ceil((len(out_f0) + length) / step) * step) - len(out_f0)
        target = int(max(0.6 * length, min(length, room)))
    src = np.linspace(s0, s1 - 1, max(1, int(target))).round().astype(int)
    voiced = f0[s0:s1][f0[s0:s1] > 0]
    if len(voiced):
        mid = 69 + 12 * np.log2(np.median(voiced) / 440)
        note = snap(mid) + jumps[(n + rng.integers(0, len(jumps))) % len(jumps)] + a.shift
    for q in src:
        f = f0[q]
        if f > 0 and len(voiced):
            m = 69 + 12 * np.log2(f / 440)
            f = 440 * 2 ** ((note + a.keep * (m - mid) - 69) / 12)
        out_f0.append(f); out_sp.append(sp[q]); out_ap.append(ap[q])
    cursor = len(out_f0)
    prev_end_src = s1
    if len(voiced):
        placed.append([round(slot0 * fp / 1000, 4), round(len(src) * fp / 1000, 4), int(note)])

F0 = np.array(out_f0, dtype=np.float64)
SP = np.ascontiguousarray(np.array(out_sp, dtype=np.float64))
AP = np.ascontiguousarray(np.array(out_ap, dtype=np.float64))
z = pyworld.synthesize(F0, SP, AP, sr, frame_period=fp)
z = resample_poly(z, rate, sr)
z *= 0.9 / max(1e-9, np.max(np.abs(z)))
sf.write(a.out, z.astype(np.float32), rate, subtype="FLOAT")
import json as _json
open(a.out + ".notes.json", "w").write(_json.dumps(placed))
print(f"syllablevox: {len(segs)} syllables, {len(x) / sr:.2f} s → {len(z) / rate:.2f} s")
