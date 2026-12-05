#!/usr/bin/env python3
"""lingua.py — the lead sung in another language, on the English take's clock.

    lingua.py jobs.json out.wav

@jeffrey 2026-12-04: "a danish translated version of this track … the whole thing translated
… an internationalization path". jobs.json: {"sr": 48000, "length": seconds,
"phrases": [{"wav": spoken phrase, "syllables": n, "notes": [[start s, len s, midi], …]}]}.

Each phrase was spoken (jeffrey-pvc, in the language) as one breath. GROK: its loudness,
smoothed, is cut at its n-1 deepest dips (no syllable under 60 ms) into exactly n
syllables. SING: each syllable goes through pop/cult/bin/sing.py on its note for its
length (vowel held, consonants kept), and lands at the note's start. The out file is the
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
    hop = int(0.005 * sr)
    e = np.array([np.sqrt(np.mean(y[i:i + hop] ** 2) + 1e-12) for i in range(0, len(y) - hop, hop)])
    db = 20 * np.log10(e + 1e-9); k = 6
    sm = np.convolve(np.pad(db, k, mode="edge"), np.ones(2 * k + 1) / (2 * k + 1), "valid")
    on = np.where(sm > sm.max() - 35)[0]
    a, b = (on[0], on[-1] + 1) if len(on) else (0, len(sm))
    cands = [i for i in range(a + 12, b - 12) if sm[i] == sm[i - 8:i + 9].min()]
    cands.sort(key=lambda i: sm[i]); chosen = []
    for i in cands:
        if len(chosen) == n - 1: break
        if all(abs(i - c) >= 12 for c in chosen): chosen.append(i)
    if len(chosen) < n - 1:   # too few dips: split the longest pieces evenly
        while len(chosen) < n - 1:
            edges = sorted([a] + chosen + [b]); gaps = np.diff(edges); j = int(np.argmax(gaps))
            chosen.append(edges[j] + gaps[j] // 2)
    edges = sorted([a] + chosen + [b])
    return [(edges[i] * hop, edges[i + 1] * hop) for i in range(n)]

with tempfile.TemporaryDirectory() as d:
    for p in jobs["phrases"]:
        y, sr = sf.read(p["wav"])
        if y.ndim > 1: y = y.mean(axis=1)
        segs = cut(y, sr, p["syllables"])
        for (s0, s1), (start, length, midi) in zip(segs, p["notes"]):
            seg = y[max(0, s0 - int(0.01 * sr)):s1 + int(0.01 * sr)]
            sf.write(f"{d}/in.wav", seg.astype(np.float32), sr, subtype="FLOAT")
            name = f"{NAMES[midi % 12]}{midi // 12 - 1}"
            r = subprocess.run([sys.executable, str(SING), f"{d}/in.wav", f"{d}/out.wav", "--notes", f"{name}:{max(0.12, length):.3f}",
                                "--f0-floor", "70", "--release-ms", "90", "--attack-ms", "12", "--vibrato-cents", "22"], capture_output=True, text=True)
            if r.returncode != 0: sys.exit(f"lingua: sing.py failed: {r.stderr[-400:]}")
            z, zr = sf.read(f"{d}/out.wav")
            if z.ndim > 1: z = z.mean(axis=1)
            if zr != SR:
                from scipy.signal import resample_poly
                z = resample_poly(z, SR, zr)
            o = int(start * SR); m = min(len(z), len(out) - o)
            if m > 0: out[o:o + m] += z[:m]
        print(f"lingua: {p['syllables']} syllables of {Path(p['wav']).name}")
out *= 0.9 / max(1e-9, np.abs(out).max())
sf.write(out_f, out[:int(jobs["length"] * SR)].astype(np.float32), SR, subtype="FLOAT")
