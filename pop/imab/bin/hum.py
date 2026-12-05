#!/usr/bin/env python3
"""hum.py — jeffrey humming, made from his own voice.

    hum.py performance.wav out.wav notes.json [--vowel 14.65:15.10] [--seed 1]

@jeffrey 2026-12-04: "in the opening bars before his vocals start can we also bring in
some humming along, in jeffrey's voice, so we can get some harmonic Hanson-like" thing.

His voice's colour is taken from his own take: the spectral envelope (WORLD cheaptrick)
of a sustained "oo" (the "room" at --vowel, seconds into the take), averaged over its
voiced frames. A hum is that "oo" with the lips closed: the same envelope with the
mouth's resonances above ~600 Hz pulled down and a nasal hum near 250 Hz lifted. Each
note can open from the hum toward the "oo" (its `open`, 0…1), as a group of singers
does when a bed of "mmm" blooms into "ooh".

notes.json: [[start s, length s, midi, open], ...]. Pitch glides 60 ms into each note
from the last, a slow drift of a few cents keeps it human, vibrato grows after 400 ms.
Writes 48 kHz mono float.
"""
import argparse
import json

import numpy as np
import pyworld
import soundfile as sf
from scipy.signal import resample_poly

p = argparse.ArgumentParser()
p.add_argument("perf"); p.add_argument("out"); p.add_argument("notes")
p.add_argument("--vowel", default="14.65:15.10")
p.add_argument("--seed", type=int, default=1)
a = p.parse_args()

y, rate = sf.read(a.perf)
if y.ndim > 1:
    y = y.mean(axis=1)
sr = 24000
v0, v1 = (float(s) for s in a.vowel.split(":"))
seg = resample_poly(y[int(v0 * rate):int(v1 * rate)], sr, rate).astype(np.float64)
f0, t = pyworld.harvest(seg, sr, f0_floor=70, f0_ceil=600, frame_period=5)
f0 = pyworld.stonemask(seg, f0, t, sr)
sp = pyworld.cheaptrick(seg, f0, t, sr)
ap = pyworld.d4c(seg, f0, t, sr)
vo = f0 > 0
if not vo.any():
    raise SystemExit("hum.py: no voiced frames in the vowel window")
ooh = np.exp(np.mean(np.log(sp[vo] + 1e-16), axis=0))
air = np.mean(ap[vo], axis=0)
bins = np.arange(len(ooh)) * (sr / 2) / (len(ooh) - 1)
closed = 1 / (1 + (bins / 600) ** 4) + 0.8 * np.exp(-((bins - 250) / 90) ** 2)   # lips shut, nose open
hum = ooh * closed ** 2

notes = json.loads(open(a.notes).read())
total = max(s + d for s, d, *_ in notes) + 0.4
fp = 5.0
N = int(total / (fp / 1000)) + 1
rng = np.random.default_rng(a.seed)
drift = np.cumsum(rng.normal(0, 0.6, N)); drift = 6 * drift / max(1e-9, np.abs(drift).max())   # cents
F0 = np.zeros(N); SP = np.tile(hum, (N, 1)) * 1e-6; AP = np.tile(air, (N, 1)); AMP = np.zeros(N)
last = None
for s, d, m, op in notes:
    i0, i1 = int(s / (fp / 1000)), min(N, int((s + d) / (fp / 1000)))
    for i in range(i0, i1):
        tt = (i - i0) * fp / 1000
        target = m
        if last is not None and tt < 0.06:
            target = last + (m - last) * (tt / 0.06)
        vib = 22 * min(1, max(0, (tt - 0.4) / 0.6)) * np.sin(2 * np.pi * 5.2 * tt)
        F0[i] = 440 * 2 ** ((target - 69 + (drift[i] + vib) / 100) / 12)
        o = op * min(1, tt / max(0.2, 0.6 * d))
        SP[i] = np.exp((1 - o) * np.log(hum + 1e-16) + o * np.log(ooh + 1e-16))
        AMP[i] = min(1, tt / 0.08) * min(1, (s + d - (i0 * fp / 1000 + tt)) / 0.15)
    last = m
z = pyworld.synthesize(F0, np.ascontiguousarray(SP), np.ascontiguousarray(AP), sr, frame_period=fp)
amp = np.interp(np.arange(len(z)) / sr, np.arange(N) * fp / 1000, AMP)
z = resample_poly(z * amp, rate, sr)
z *= 0.9 / max(1e-9, np.max(np.abs(z)))
sf.write(a.out, z.astype(np.float32), rate, subtype="FLOAT")
print(f"hum: {len(notes)} notes, {total:.1f} s")
