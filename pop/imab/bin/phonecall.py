#!/usr/bin/env python3
"""phonecall.py — a voice heard over a Skype call.

    phonecall.py in.wav out.wav [--seed N] [--drops N]

Wideband VoIP, not a landline (@jeffrey 2026-12-04: the heavy 8 kHz mu-law version
was "too weird"; then "a little too airy, could use some more low tones"): 110 Hz-5 kHz
with the chest lifted (+5 dB shelf under 300 Hz) and the hiss band cut, a gentle 3:1 leveller with makeup, and one lost
packet of 25-45 ms ramped so it ticks rather than clicks. Mono, 48 kHz float out.
Seeded, so a bake is reproducible.
"""
import argparse
import subprocess

import numpy as np
import soundfile as sf

p = argparse.ArgumentParser()
p.add_argument("inp"); p.add_argument("out")
p.add_argument("--seed", type=int, default=7)
p.add_argument("--drops", type=int, default=1)
# A LINE PLACED ON THE GRID (@jeffrey 2026-12-06, of Fia's voxed lines: "make sure her
# voxxed syllables are correctly start and end timed … and we dont lose any words"): its
# start is kept (the leading trim moved the whole line 20-60 ms early, by however quiet its
# first attack was), and the lost packet falls only inside a held vowel, never on a word's start
p.add_argument("--placed", action="store_true")
a = p.parse_args()

SR = 48000
af = ("" if a.placed else "silenceremove=start_periods=1:start_threshold=-45dB,areverse,") + (
      "areverse," if a.placed else "") + (
      "silenceremove=start_periods=1:start_threshold=-45dB,areverse,"
      "highpass=f=110:poles=2,lowpass=f=5000:poles=2,"
      "bass=g=5:f=300:w=0.8,equalizer=f=3600:t=q:w=1.2:g=-3,"
      "acompressor=threshold=-20dB:ratio=3:attack=5:release=80:makeup=4")
y = subprocess.run(["ffmpeg", "-v", "error", "-i", a.inp, "-af", af, "-ac", "1", "-ar", str(SR), "-f", "f32le", "-"],
                   capture_output=True, check=True).stdout
y = np.frombuffer(y, dtype=np.float32).copy()
rng = np.random.default_rng(a.seed)
voiced = np.nonzero(np.abs(y) > 0.05)[0]
if a.drops and len(voiced) > SR // 4:
    ramp = int(0.002 * SR)
    for _ in range(a.drops):
        at, n = int(rng.integers(voiced[0], voiced[-1])), int(rng.uniform(0.025, 0.045) * SR)
        if a.placed:
            w = int(0.02 * SR); env = np.sqrt(np.convolve(y ** 2, np.ones(w) / w, "same")); pad = int(0.04 * SR)
            held = env >= 0.35 * env.max()
            ok = [i for i in range(pad, len(y) - n - pad, int(0.005 * SR)) if held[i - pad:i + n + pad].all()]
            if not ok:
                continue
            at = int(ok[int(rng.integers(0, len(ok)))])
        if a.placed:   # (a placed line's packet fades over 10 ms: a 2 ms ramp ticked in her held vowels)
            ramp = int(0.01 * SR)
        g = np.full(n, 0.05); g[:ramp] = np.linspace(1, 0.05, ramp); g[-ramp:] = np.linspace(0.05, 1, ramp)
        y[at:at + n] *= g[:len(y[at:at + n])]
sf.write(a.out, (0.8 * y / max(1e-9, np.max(np.abs(y)))).astype(np.float32), SR, subtype="FLOAT")
