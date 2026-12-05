#!/usr/bin/env python3
"""satb.py — his pass arranged for a classical four-part choir.

    satb.py lead.wav melody.json chords.json out-prefix

@jeffrey 2026-12-04, on the 128-voice room: copies of one take "won't sound like a real
choir, so let's model that classical choral arrangement out". Each section is his own
performance resynthesised with WORLD — his timing, scoops and vibrato kept, moved to the
section's line, the spectral envelope warped toward the section's voice:

    S  sopranos   the melody an octave up              formants ×1.20 (a woman's)
    A  altos      the chord tone under the sopranos    formants ×1.13
                  (at least a third below, in G3–D5)
    T  tenors     a chord tone in C3–G4, moving as little as it can from the last
    B  basses     the chord's root in E2–C4                formants ×0.88 (darker)

chords.json: [[seconds, [pitch classes, root first]], ...] on the pass's own clock.
Writes <out-prefix>-{S,A,T,B}.wav at 48 kHz mono float, voiced frames carried with a
little of his breath so the words still come through.
"""
import json
import re
import sys

import numpy as np
import pyworld
import soundfile as sf
from scipy.signal import butter, resample_poly, sosfiltfilt

source, guide_file, chords_file, prefix = sys.argv[1:5]
lead, rate = sf.read(source)
if lead.ndim > 1:
    lead = lead.mean(axis=1)
sr = rate // 2
x = resample_poly(lead, 1, 2)
f0, t = pyworld.harvest(x, sr, f0_floor=65, f0_ceil=600, frame_period=5)
f0 = pyworld.stonemask(x, f0, t, sr)
env = pyworld.cheaptrick(x, f0, t, sr)
ap = pyworld.d4c(x, f0, t, sr)
bins = np.arange(env.shape[1])

names = {"C": 0, "D": 2, "E": 4, "F": 5, "G": 7, "A": 9, "B": 11}
def midi(name):
    m = re.match(r"([A-G])(#|b)?(-?\d+)", name)
    return 12 * (int(m.group(3)) + 1) + names[m.group(1)] + {"#": 1, "b": -1, None: 0}[m.group(2)]

guide = json.loads(open(guide_file).read())
starts = np.array([g[0] for g in guide])
notes = np.array([midi(g[1]) for g in guide])
chords = json.loads(open(chords_file).read())
cstart = np.array([c[0] for c in chords])

def chord_at(s):
    return chords[max(0, int(np.searchsorted(cstart, s, side="right")) - 1)][1]

def tones(pcs, lo, hi):
    return [m for m in range(lo, hi + 1) if m % 12 in pcs]

# the four lines, one note per syllable of the guide
S, A, T, B = [], [], [], []
prev_t = 55
for s0, mel in zip(starts, notes):
    pcs = chord_at(s0)
    sop = int(mel) + 12
    alt = [m for m in tones(pcs, 55, 74) if m <= sop - 3]
    a = max(alt) if alt else sop - 5
    ten = tones(pcs, 48, 67)
    tn = min(ten, key=lambda m: (abs(m - prev_t), m)) if ten else 55
    prev_t = tn
    bass = [m for m in range(40, 61) if m % 12 == pcs[0]]
    S.append(sop); A.append(a); T.append(tn); B.append(bass[0] if bass else 43)

at = np.clip(np.searchsorted(starts, t, side="right") - 1, 0, len(notes) - 1)
melody = notes[at].astype(float)
voiced = (f0 > 0).astype(float)
gain = np.interp(np.arange(len(x)) / sr, t, np.maximum(voiced, 0.25))
SECTIONS = {"S": (S, 1.20, 0.9), "A": (A, 1.13, 0.85), "T": (T, 1.0, 0.85), "B": (B, 0.88, 0.95)}
for name, (line, formant, level) in SECTIONS.items():
    shift = np.array(line, float)[at] - melody
    w = 6
    shift = np.convolve(np.pad(shift, w, mode="edge"), np.ones(2 * w + 1) / (2 * w + 1), "valid")
    shaped = np.array([np.interp(bins / formant, bins, frame) for frame in env])
    pitch = f0 * 2 ** (shift / 12)
    voice = pyworld.synthesize(pitch, shaped, ap, sr, frame_period=5)[:len(x)] * gain
    voice = sosfiltfilt(butter(2, [70 if name == "B" else 110, 7000], "bandpass", fs=sr, output="sos"), voice)
    out = resample_poly(voice, 2, 1)[:len(lead)]
    out *= level * np.sqrt(np.mean(lead ** 2)) / max(1e-9, np.sqrt(np.mean(out ** 2)))
    sf.write(f"{prefix}-{name}.wav", out.astype(np.float32), rate, subtype="FLOAT")
    print(f"satb {name}: {line[0]}… formants ×{formant}")
