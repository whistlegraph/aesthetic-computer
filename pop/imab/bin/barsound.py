#!/usr/bin/env python3
"""barsound.py — the sound of the mix, bar by bar.

    barsound.py mix.wav [--bpm 124] [--offset 0]

For each bar: loudness (short-term RMS, dB), brightness (spectral centroid, Hz), low share
(energy under 150 Hz, dB against the whole), presence (2-5 kHz, dB), width (side over mid,
dB) and punch (crest factor, dB). A bar out of line with its neighbours is flagged.
"""
import argparse

import numpy as np
import soundfile as sf
from scipy.signal import butter, sosfilt

p = argparse.ArgumentParser()
p.add_argument("wav")
p.add_argument("--bpm", type=float, default=124)
p.add_argument("--offset", type=float, default=0)
a = p.parse_args()

y, sr = sf.read(a.wav, always_2d=True)
L, R = y[:, 0], y[:, 1]
M, S = (L + R) / 2, (L - R) / 2
bar = 4 * 60 / a.bpm
lo = sosfilt(butter(4, 150, "lp", fs=sr, output="sos"), M)
pr = sosfilt(butter(4, [2000, 5000], "bp", fs=sr, output="sos"), M)
db = lambda x: 10 * np.log10(np.mean(x ** 2) + 1e-12)
rows = []
n = int((len(M) / sr - a.offset) / bar)
for b in range(n):
    i0, i1 = int((a.offset + b * bar) * sr), int((a.offset + (b + 1) * bar) * sr)
    m, s = M[i0:i1], S[i0:i1]
    spec = np.abs(np.fft.rfft(m * np.hanning(len(m))))
    freqs = np.fft.rfftfreq(len(m), 1 / sr)
    cen = float(np.sum(freqs * spec) / (np.sum(spec) + 1e-12))
    rows.append((b, db(m), cen, db(lo[i0:i1]) - db(m), db(pr[i0:i1]) - db(m), db(s) - db(m),
                 20 * np.log10(np.max(np.abs(m)) + 1e-9) - db(m)))
arr = np.array([r[1:] for r in rows])
print(" bar   time   loud  bright   low   pres  width  punch")
for k, r in enumerate(rows):
    lo_, hi_ = max(0, k - 4), min(len(rows), k + 5)
    nb = np.median(arr[lo_:hi_], axis=0)
    flag = []
    if r[1] - nb[0] > 2.5: flag.append("jumps up")
    if r[5] - nb[4] > 3: flag.append("wide")
    if r[3] - nb[2] < -4: flag.append("thin")
    if r[4] - nb[3] > 3: flag.append("harsh")
    t = a.offset + r[0] * bar
    print(f"{r[0]:4d} {int(t // 60)}:{t % 60:04.1f} {r[1]:6.1f} {r[2]:6.0f} {r[3]:6.1f} {r[4]:6.1f} {r[5]:6.1f} {r[6]:6.1f}  {' '.join(flag)}")
