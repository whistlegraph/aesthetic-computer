#!/usr/bin/env python3
"""lingua.py — the lead sung in another language, on the English take's clock.

    lingua.py jobs.json out.wav

@jeffrey 2026-12-04: "a danish translated version of this track … the whole thing translated
… an internationalization path". jobs.json: {"sr": 48000, "length": seconds,
"phrases": [{"wav": spoken phrase, "syllables": n, "notes": [[start s, len s, midi], …]}]}.

Each phrase was spoken (jeffrey-pvc, in the language) as one breath. GROK: it is cut into exactly
n syllables around its vowels (see cut()). SING: each syllable is sung from the whole line's WORLD analysis on its note for
its length (vowel held, consonants kept), and lands at the note's start. The out file is the
whole pass on the English pass clock, so everything timed to the English take still fits.
"""
import json
import subprocess
import sys
import tempfile
from pathlib import Path

import numpy as np
import soundfile as sf

SING = Path(__file__).resolve().parents[2] / "cult/bin/sing.py"
NAMES = ["C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B"]
jobs = json.loads(Path(sys.argv[1]).read_text()); out_f = sys.argv[2]
SR = jobs["sr"]; out = np.zeros(int(jobs["length"] * SR) + SR)

def cut(y, sr, n):
    """n syllables, cut around their vowels (@jeffrey 2026-12-04: "there are broken squeak
    sounds"): cut at loudness dips alone, a syllable could land on its consonant only, and
    sing.py, finding no voice in it, passed the raw consonant through stretched — a squeak.
    So: the line's voiced runs (WORLD harvest) are the vowels; close gaps under 30 ms, drop
    runs under 40 ms; merge the closest neighbours, or split the longest run at its deepest
    dip, until there is one per syllable; each boundary falls a third of the way into the gap
    after a vowel, so the next syllable keeps its onset consonant."""
    import pyworld as pw
    x = np.ascontiguousarray(y.astype(np.float64)); fp = 5.0; hop = int(sr * fp / 1000)
    f0, _ = pw.harvest(x, sr, f0_floor=65, f0_ceil=500, frame_period=fp)
    v = f0 > 0; N = len(v)
    e = np.array([np.sqrt(np.mean(x[i * hop:(i + 1) * hop] ** 2) + 1e-12) for i in range(N)])
    runs, i = [], 0
    while i < N:
        if not v[i]: i += 1; continue
        j = i
        while j < N and v[j]: j += 1
        if runs and i - runs[-1][1] < 6: runs[-1][1] = j
        else: runs.append([i, j])
        i = j
    runs = [r for r in runs if r[1] - r[0] >= 8] or [[0, N]]
    while len(runs) > n:
        g = int(np.argmin([runs[k + 1][0] - runs[k][1] for k in range(len(runs) - 1)]))
        runs[g] = [runs[g][0], runs[g + 1][1]]; del runs[g + 1]
    while len(runs) < n:
        k = int(np.argmax([r[1] - r[0] for r in runs])); r0, r1 = runs[k]
        mid = r0 + 8 + int(np.argmin(e[r0 + 8:r1 - 8])) if r1 - r0 > 20 else (r0 + r1) // 2
        runs[k:k + 1] = [[r0, mid], [mid, r1]]
    db = 20 * np.log10(e + 1e-9); on = np.where(db > db.max() - 35)[0]
    a, b = (on[0], on[-1] + 1) if len(on) else (0, N)
    edges = [min(a, runs[0][0])] + [runs[k][1] + (runs[k + 1][0] - runs[k][1]) // 3 for k in range(n - 1)] + [max(b, runs[-1][1])]
    return [(edges[k] * hop, edges[k + 1] * hop) for k in range(n)]

# SING, from the whole line's analysis (@jeffrey 2026-12-04, "broken squeak sounds": each
# syllable analysed alone, as a tiny clip, often read as no voice at all, and passed through
# raw). The line is analysed once by WORLD; each syllable's frames are then sung: its leading
# and trailing consonants at their own length, its vowel stretched to fill the note, the pitch
# set to the note (a 50 ms glide in, a third of his own movement kept, vibrato after 300 ms).
# A syllable the analysis still hears no voice in is voiced on its loudest frames.
import pyworld as pw
from scipy.signal import resample_poly
FP = 5.0
for p in jobs["phrases"]:
    y, sr = sf.read(p["wav"])
    if y.ndim > 1: y = y.mean(axis=1)
    x = np.ascontiguousarray(y.astype(np.float64)); hop = int(sr * FP / 1000)
    f0, t = pw.harvest(x, sr, f0_floor=65, f0_ceil=500, frame_period=FP)
    f0 = pw.stonemask(x, f0, t, sr); sp = pw.cheaptrick(x, f0, t, sr); ap = pw.d4c(x, f0, t, sr)
    N = len(f0); e = np.array([np.sqrt(np.mean(x[i * hop:(i + 1) * hop] ** 2) + 1e-12) if i * hop < len(x) else 1e-6 for i in range(N)])
    for (s0, s1), (start, length, midi) in zip(cut(y, sr, p["syllables"]), p["notes"]):
        a, b = s0 // hop, min(N, max(s0 // hop + 2, s1 // hop))
        fv = f0[a:b].copy(); ee = e[a:b]
        if (fv > 0).mean() < 0.15:   # no voice heard: voice its loudest frames
            loud = ee >= np.percentile(ee, 40); fv[:] = 0; fv[loud] = 130.0
        vi = np.where(fv > 0)[0]
        v0, v1 = (vi[0], vi[-1] + 1) if len(vi) else (0, len(fv))
        # exactly the note's length — never into the next note (a longer syllable ran on
        # over it, a held wrong pitch); consonants too long for the note squeeze in with it
        n_out = max(4, int(round(length / (FP / 1000))))
        stretch = n_out - (v0 + (len(fv) - v1))
        if stretch >= 1:
            src = np.concatenate([np.arange(a, a + v0), a + v0 + np.linspace(0, max(0, v1 - v0 - 1), stretch), np.arange(a + v1, b)])
        else:
            src = np.linspace(a, b - 1, n_out)
        src_i = np.clip(np.round(src).astype(int), 0, N - 1)
        target = 440 * 2 ** ((midi - 69) / 12)
        own = fv[np.clip(src_i - a, 0, len(fv) - 1)]
        med = np.median(own[own > 0]) if (own > 0).any() else target
        F = np.zeros(len(src)); tt = np.arange(len(src)) * FP / 1000
        for i in range(len(src)):
            if own[i] <= 0: continue
            dev = (12 * np.log2(own[i] / med)) * 0.33
            vib = 22 * min(1, max(0, (tt[i] - 0.3) / 0.4)) * np.sin(2 * np.pi * 5.3 * tt[i]) / 100
            glide = -1.0 * max(0, 1 - tt[i] / 0.05)
            F[i] = target * 2 ** ((dev + vib + glide) / 12)
        z = pw.synthesize(F, np.ascontiguousarray(sp[src_i]), np.ascontiguousarray(ap[src_i]), sr, frame_period=FP)
        if sr != SR: z = resample_poly(z, SR, sr)
        k1, k2 = int(0.008 * SR), int(0.06 * SR)
        z[:k1] *= np.linspace(0, 1, k1); z[-k2:] *= np.linspace(1, 0, k2)
        o = int(start * SR); m = min(len(z), len(out) - o)
        if m > 0: out[o:o + m] += z[:m]
    print(f"lingua: {p['syllables']} syllables of {Path(p['wav']).name}")
out *= 0.9 / max(1e-9, np.abs(out).max())
sf.write(out_f, out[:int(jobs["length"] * SR)].astype(np.float32), SR, subtype="FLOAT")
