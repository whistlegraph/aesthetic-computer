#!/usr/bin/env python3
"""intro-air.py — the room tone under the record's first ten seconds.

The opening is built from samples, and each one brings its own hiss and takes it away
again when it ends: measured in the 6-16 kHz band, the floor of the first ten seconds
moved between -55 and -69 dB, with a 13 dB hole at 0:09. This reads that floor from a
premaster baked WITHOUT the bed (hitbaker --reveal --no-air-bed), takes each frequency's
quiet level there (the 30th percentile over time above 2 kHz, rolled off 12 dB/octave
below it, where the piano covers everything), and prints 14 s of steady stereo noise
with exactly that spectrum. hitbaker lays it under the opening and fades it out as the
band arrives, so the air never dies between samples.

  pop/.venv/bin/python pop/imab/bin/intro-air.py ~/.cache/ac/imab/reveal/.hitbaker.f32
"""
import sys, numpy as np
from scipy.signal import stft, istft
SR, N, SECS = 48000, 2048, 14
src = np.fromfile(sys.argv[1], np.float32, count=2 * SR * 10).reshape(-1, 2)
out = np.zeros((SR * SECS, 2), np.float32)
rng = np.random.default_rng(20261206)
for c in (0, 1):
    f, _, Z = stft(src[:, c], SR, nperseg=N)
    prof = np.percentile(np.abs(Z), 30, axis=1)
    k2 = np.searchsorted(f, 2000)
    prof[:k2] = prof[k2] * (np.maximum(f[:k2], 20) / 2000) ** 2
    frames = SR * SECS // (N // 2) + 4
    W = prof[:, None] * np.exp(2j * np.pi * rng.random((len(f), frames)))
    _, y = istft(W, SR, nperseg=N)
    out[:, c] = y[: SR * SECS]
# level: the bed alone sits at the opening's typical floor (the median 100 ms frame of the
# source in the 6-16 kHz band), so the holes close to it and nothing else moves
from scipy.signal import butter, sosfilt
sos = butter(4, [6000, 16000], "bp", fs=SR, output="sos")
band = lambda x: np.sqrt((sosfilt(sos, x.mean(1))[: len(x) // 4800 * 4800].reshape(-1, 4800) ** 2).mean(1))
out *= np.median(band(src)) / np.median(band(out))
out.tofile(sys.argv[2] if len(sys.argv) > 2 else __file__.replace("bin/intro-air.py", "samples/air/intro-air.f32"))
print("intro air: rms %.5f (%.1f dB)" % (np.sqrt((out ** 2).mean()), 20 * np.log10(np.sqrt((out ** 2).mean()))))
