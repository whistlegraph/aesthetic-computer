#!/usr/bin/env python3
"""voxshift.py — speech moved in pitch by aesthetivox (WORLD), its own melody kept.

    voxshift.py in.wav out.wav --semitones -4.15

@jeffrey 2026-12-04, of the intro clip pitched down to his own speaking voice: a phase
vocoder "sounds very metallic … i'd rather use aesthetivox". The aesthetivox chain
(pop/bin/pitchsnap_world.py, pop/cult/bin/sing.py) without the snapping:
harvest + stonemask f0, cheaptrick envelope (the formants, his voice), d4c aperiodicity;
the f0 curve multiplied, everything else kept; then, as sing.py does, the source itself
composited back over the unvoiced stretches, so the s, t and k stay real.
"""
import argparse

import numpy as np
import pyworld as pw
import soundfile as sf

p = argparse.ArgumentParser()
p.add_argument("inp"); p.add_argument("out")
p.add_argument("--semitones", type=float, required=True)
a = p.parse_args()
x, sr = sf.read(a.inp)
if x.ndim > 1: x = x.mean(axis=1)
x = x.astype(np.float64)
fp = 5.0
f0, t = pw.harvest(x, sr, f0_floor=65, f0_ceil=500, frame_period=fp)
f0 = pw.stonemask(x, f0, t, sr)
sp = pw.cheaptrick(x, f0, t, sr)
ap = pw.d4c(x, f0, t, sr)
y = pw.synthesize(f0 * 2 ** (a.semitones / 12), sp, ap, sr, frame_period=fp)[:len(x)]
y = np.pad(y, (0, len(x) - len(y)))
# voicing mask per sample, smoothed over 20 ms: voiced = WORLD, unvoiced = the source
v = np.interp(np.arange(len(x)) / sr, t, (f0 > 0).astype(float))
k = int(0.02 * sr); v = np.convolve(v, np.ones(k) / k, "same")
z = v * y + (1 - v) * x
z *= np.abs(x).max() / max(1e-9, np.abs(z).max())
sf.write(a.out, z.astype(np.float32), sr, subtype="FLOAT")
print(f"voxshift: {a.semitones:+.2f} st, {len(x) / sr:.2f} s")
